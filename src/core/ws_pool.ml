module A = Atomic
module WSQ = Ws_deque_
include Runner
module RI = Runner.For_runner_implementors

type state = {
  active: bool A.t;  (** Becomes [false] when the pool is shutdown. *)
  mutable workers: worker_state array;  (** Fixed set of workers. *)
  mutable threads: Thread.t array;
  main_q: RI.task Queue.t;  (** Main queue for tasks coming from the outside *)
  mutable idle: worker_state list;
      (** Parked workers, protected by mutex. LIFO: waking the most recently
          parked worker keeps the others asleep. *)
  n_idle: int A.t;  (** Length of [idle], written under mutex, read freely *)
  mutex: Mutex.t;
  mutable as_runner: t;
  on_exn: exn -> Printexc.raw_backtrace -> unit;
}
(** internal state *)

and worker_state = {
  st: state;
  q: RI.task WSQ.t;  (** Work stealing queue *)
  rng: Random.State.t;
  parker: Parker_.t;  (** Used to block/unblock the worker thread reliably *)
  mutable is_idle: bool;  (** In [st.idle], protected by [st.mutex] *)
}
(** State for a given worker. Only this worker is allowed to push into the
    queue, but other workers can come and steal from it if they're idle. *)

type RI.worker_view += Ws_worker of worker_state

exception No_more_tasks

let[@inline] size_ (self : state) = Array.length self.workers

let num_tasks_ (self : state) : int =
  let n = ref 0 in
  n := Queue.length self.main_q;
  Array.iter (fun w -> n := !n + WSQ.size w.q) self.workers;
  !n

(** Take an idle worker. Precondition: we hold the mutex. The caller must unpark
    it. *)
let pop_idle_ (self : state) : worker_state option =
  match self.idle with
  | [] -> None
  | w :: tl ->
    self.idle <- tl;
    A.decr self.n_idle;
    w.is_idle <- false;
    Some w

(** Precondition: we hold the mutex and [w.is_idle = true]. *)
let remove_idle_ (w : worker_state) : unit =
  w.st.idle <- List.filter (fun w' -> w != w') w.st.idle;
  A.decr w.st.n_idle;
  assert (A.get w.st.n_idle = List.length w.st.idle);
  w.is_idle <- false

let[@inline] unpark_worker (w : worker_state) : unit = Parker_.unpark w.parker

(** Wake up an idle worker, if there's any. *)
let wake_one_ (self : state) : unit =
  if A.get self.n_idle > 0 then (
    Mutex.lock self.mutex;
    let w = pop_idle_ self in
    Mutex.unlock self.mutex;
    Option.iter unpark_worker w
  )

(** Push into worker's local queue, open to work stealing. precondition: this
    runs on the worker thread whose state is [self] *)
let schedule_on_current_worker (self : worker_state) task : unit =
  let pushed = WSQ.push self.q task in
  if pushed then
    wake_one_ self.st
  else (
    (* overflow into main queue *)
    Mutex.lock self.st.mutex;
    Queue.push task self.st.main_q;
    (* wake up one idle worker, if any *)
    let w = pop_idle_ self.st in
    Mutex.unlock self.st.mutex;
    Option.iter unpark_worker w
  )

(** Push into the shared queue of this pool *)
let schedule_in_main_queue (self : state) task : unit =
  (* check [active] under the lock: workers only exit after seeing it false
     with an empty [main_q] under this lock, so a task pushed here is run *)
  Mutex.lock self.mutex;
  if not (A.get self.active) then (
    Mutex.unlock self.mutex;
    (* notify the caller that scheduling tasks is no
       longer permitted *)
    raise Shutdown
  );
  Queue.push task self.main_q;
  let w = pop_idle_ self in
  Mutex.unlock self.mutex;
  Option.iter unpark_worker w

let schedule_local_ (st : state) (w : RI.worker) (task : RI.task) : unit =
  match w.view with
  (* we're on this same pool, schedule in the worker's state. Otherwise
     we might also be on pool A but asking to schedule on pool B,
     so we have to check that identifiers match. *)
  | Ws_worker ws when st == ws.st -> schedule_on_current_worker ws task
  | _ -> schedule_in_main_queue st task

exception Got_task of RI.task

(** Try to steal a task. *)
let try_to_steal_work_once_ (self : worker_state) : RI.task option =
  let init = Random.State.int self.rng (Array.length self.st.workers) in
  try
    for i = 0 to Array.length self.st.workers - 1 do
      let w' =
        Array.unsafe_get self.st.workers
          ((i + init) mod Array.length self.st.workers)
      in

      (* no self-stealing! *)
      if self != w' then (
        match WSQ.steal w'.q with
        | Some t -> raise_notrace (Got_task t)
        | None -> ()
      )
    done;
    None
  with Got_task t -> Some t

let rec get_next_task (self : worker_state) : RI.task =
  (* see if we can empty the local queue *)
  match WSQ.pop_exn self.q with
  | task ->
    if WSQ.size self.q > 0 then wake_one_ self.st;
    task
  | exception WSQ.Empty -> try_to_steal_from_other_workers_ self

and try_to_steal_from_other_workers_ (self : worker_state) =
  match try_to_steal_work_once_ self with
  | Some task -> task
  | None -> wait_on_main_queue self

and wait_on_main_queue (self : worker_state) : RI.task =
  Mutex.lock self.st.mutex;
  match Queue.pop self.st.main_q with
  | task ->
    Mutex.unlock self.st.mutex;
    task
  | exception Queue.Empty ->
    if not (A.get self.st.active) then (
      (* shutting down, exit. Tasks overflowing into [main_q] from now on are
         still run by the remaining workers, with less parallelism: they come
         from a running worker, which drains [main_q] before exiting. *)
      Mutex.unlock self.st.mutex;
      raise No_more_tasks
    );

    (* register as idle to be sure not to miss a new main-queue task *)
    self.is_idle <- true;
    self.st.idle <- self :: self.st.idle;
    A.incr self.st.n_idle;
    Mutex.unlock self.st.mutex;

    (* try to steal a task anyway, in case one was made available in the mean
       time. Must come after registering as idle. *)
    (match try_to_steal_work_once_ self with
    | Some task ->
      Mutex.lock self.st.mutex;
      (* not waiting on main queue anymore *)
      let is_idle = self.is_idle in
      if is_idle then remove_idle_ self;
      Mutex.unlock self.st.mutex;
      if not is_idle then (
        (* a waker picked us for its task, pass the wakeup on *)
        Parker_.park self.parker;
        wake_one_ self.st
      );
      task
    | None ->
      (* just gotta wait *)
      Parker_.park self.parker;
      get_next_task self)

let worker_loop (self : worker_state) : unit =
  let w =
    RI.make_worker ~view:(Ws_worker self) ~on_exn:self.st.on_exn
      self.st.as_runner
  in
  let continue = ref true in
  while !continue do
    match get_next_task self with
    | exception No_more_tasks -> continue := false
    | t -> RI.run_task w t
  done

let shutdown_ ~wait (self : state) : unit =
  if A.exchange self.active false then (
    Mutex.lock self.mutex;
    let idle = self.idle in
    self.idle <- [];
    A.set self.n_idle 0;
    List.iter (fun w -> w.is_idle <- false) idle;
    Mutex.unlock self.mutex;
    List.iter unpark_worker idle
  );
  if wait then Array.iter Thread.join self.threads

type ('a, 'b) create_args = ('a, 'b) Util_pool_.create_args
(** Arguments used in {!create}. See {!create} for explanations. *)

let create ?(on_init_thread = Util_pool_.default_thread_init_exit_)
    ?(on_exit_thread = Util_pool_.default_thread_init_exit_)
    ?(on_exn = Util_pool_.on_exn) ?num_threads ?(use_main_domain = true) ?name
    () : t =
  let num_threads = Util_pool_.num_threads ?num_threads ~use_main_domain () in
  let pool =
    {
      active = Multicore_magic.copy_as_padded (A.make true);
      workers = [||];
      threads = [||];
      main_q = Queue.create ();
      idle = [];
      (* read by every worker on each push: keep it on its own cache line *)
      n_idle = Multicore_magic.copy_as_padded (A.make 0);
      mutex = Mutex.create ();
      on_exn;
      as_runner = Runner.dummy;
    }
  in
  pool.as_runner <-
    RI.create
      ~shutdown:(fun ~wait () -> shutdown_ pool ~wait)
      ~schedule:(schedule_in_main_queue pool)
      ~schedule_local:(schedule_local_ pool)
      ~size:(fun () -> size_ pool)
      ~num_tasks:(fun () -> num_tasks_ pool)
      ();
  (* build worker states first, then start threads. this way workers do
    not see a dummy state *)
  pool.workers <-
    Array.init num_threads (fun idx ->
        {
          st = pool;
          q = WSQ.create ~dummy:RI.dummy_task ();
          rng = Random.State.make [| idx |];
          parker = Parker_.create ();
          is_idle = false;
        });
  pool.threads <-
    Util_pool_.spawn_workers ?name ~on_init_thread ~on_exit_thread ~num_threads
      ~use_main_domain (fun idx -> worker_loop pool.workers.(idx));
  pool.as_runner

let with_ ?on_init_thread ?on_exit_thread ?on_exn ?num_threads ?use_main_domain
    ?name () f =
  let pool =
    create ?on_init_thread ?on_exit_thread ?on_exn ?num_threads ?use_main_domain
      ?name ()
  in
  Fun.protect ~finally:(fun () -> shutdown pool) (fun () -> f pool)
