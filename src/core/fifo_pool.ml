include Runner
module RI = Runner.For_runner_implementors

type state = {
  mutable threads: Thread.t array;
  q: RI.task Bb_queue.t;  (** Queue for tasks. *)
}

let shutdown_ ~wait (self : state) : unit =
  Bb_queue.close self.q;
  if wait then Array.iter Thread.join self.threads

let schedule_ (self : state) (task : RI.task) : unit =
  try Bb_queue.push self.q task with Bb_queue.Closed -> raise Shutdown

let worker_loop ~on_exn runner (self : state) : unit =
  let w = RI.make_worker ~on_exn runner in
  try
    while true do
      RI.run_task w (Bb_queue.pop self.q)
    done
  with Bb_queue.Closed -> ()

type ('a, 'b) create_args = ('a, 'b) Util_pool_.create_args

let create ?(on_init_thread = Util_pool_.default_thread_init_exit_)
    ?(on_exit_thread = Util_pool_.default_thread_init_exit_)
    ?(on_exn = Util_pool_.on_exn) ?num_threads ?(use_main_domain = true) ?name
    () : t =
  let num_threads = Util_pool_.num_threads ?num_threads ~use_main_domain () in
  let pool = { threads = [||]; q = Bb_queue.create () } in
  let runner =
    RI.create
      ~shutdown:(fun ~wait () -> shutdown_ pool ~wait)
      ~schedule:(schedule_ pool)
      ~size:(fun () -> num_threads)
      ~num_tasks:(fun () -> Bb_queue.size pool.q)
      ()
  in
  pool.threads <-
    Util_pool_.spawn_workers ?name ~on_init_thread ~on_exit_thread ~num_threads
      ~use_main_domain (fun _ -> worker_loop ~on_exn runner pool);
  runner

let with_ ?on_init_thread ?on_exit_thread ?on_exn ?num_threads ?use_main_domain
    ?name () f =
  let pool =
    create ?on_init_thread ?on_exit_thread ?on_exn ?num_threads ?use_main_domain
      ?name ()
  in
  Fun.protect ~finally:(fun () -> shutdown pool) (fun () -> f pool)
