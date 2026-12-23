open Types_

type fiber = Picos.Fiber.t
type task = unit -> unit

type t = runner = {
  schedule: task_full -> unit;
  schedule_local: worker -> task_full -> unit;
  shutdown: wait:bool -> unit -> unit;
  size: unit -> int;
  num_tasks: unit -> int;
}

exception Shutdown

type _ Effect.t += Migrate : t -> unit Effect.t

let[@inline] migrate_to (r : t) : unit = Effect.perform (Migrate r)

let with_migrate_to (r : t) (f : unit -> 'a) : 'a =
  let home = (get_current_worker ()).runner in
  if home == r then
    f ()
  else (
    migrate_to r;
    match f () with
    | x ->
      migrate_to home;
      x
    | exception exn ->
      let bt = Printexc.get_raw_backtrace () in
      (* the exception of [f] wins over a failure to go back *)
      (try migrate_to home with _ -> ());
      Printexc.raise_with_backtrace exn bt
  )

let[@inline] schedule_from_current_thread (self : t) task : unit =
  let w = get_current_worker () in
  (* [w] can be stale (e.g. its loop has exited): only schedule locally from
     inside a task, as [schedule_local] requires *)
  if w.runner == self && w.cur_fiber != _dummy_fiber then
    self.schedule_local w task
  else
    self.schedule task

let[@inline] run_async ?fiber (self : t) f : unit =
  let fiber =
    match fiber with
    | Some f -> f
    | None ->
      let comp = Picos.Computation.create () in
      Picos.Fiber.create ~forbid:false comp
  in
  schedule_from_current_thread self (T_start { fiber; f })

let[@inline] shutdown (self : t) : unit = self.shutdown ~wait:true ()

let[@inline] shutdown_without_waiting (self : t) : unit =
  self.shutdown ~wait:false ()

let[@inline] num_tasks (self : t) : int = self.num_tasks ()
let[@inline] size (self : t) : int = self.size ()

let run_wait_block ?fiber self (f : unit -> 'a) : 'a =
  let q = Bb_queue.create () in
  run_async ?fiber self (fun () ->
      try
        let x = f () in
        Bb_queue.push q (Ok x)
      with exn ->
        let bt = Printexc.get_raw_backtrace () in
        Bb_queue.push q (Error (exn, bt)));
  match Bb_queue.pop q with
  | Ok x -> x
  | Error (exn, bt) -> Printexc.raise_with_backtrace exn bt

let[@inline] discontinue k exn =
  let bt = Printexc.get_raw_backtrace () in
  Effect.Deep.discontinue_with_backtrace k exn bt

(* the handler finds the fiber and its runner through [k_cur_worker], since a
   fiber can be resumed on another worker than the one that installed it *)
let handler : (unit, unit) Effect.Deep.handler =
  let current =
    Some
      (fun k ->
        match get_current_fiber_exn () with
        | fiber -> Effect.Deep.continue k fiber
        | exception exn -> discontinue k exn)
  and yield =
    Some
      (fun k ->
        let w = get_current_worker () in
        let fiber = w.cur_fiber in
        match w.runner.schedule_local w (T_yield { fiber; k }) with
        | () -> ()
        | exception exn -> discontinue k exn)
  in
  let resume_task trigger (runner : t) (task : task_full) : unit =
    (match task with
    | T_await { fiber; _ } ->
      ignore (Picos.Fiber.unsuspend fiber trigger : bool)
    | T_start _ | T_yield _ -> assert false);
    schedule_from_current_thread runner task
  in
  let effc (type a) :
      a Effect.t -> ((a, unit) Effect.Deep.continuation -> unit) option =
    function
    | Picos.Fiber.Current -> current
    | Picos.Fiber.Yield -> yield
    | Picos.Fiber.Spawn r ->
      Some
        (fun k ->
          let f () = r.main r.fiber in
          let w = get_current_worker () in
          match w.runner.schedule_local w (T_start { fiber = r.fiber; f }) with
          | () -> Effect.Deep.continue k ()
          | exception exn -> discontinue k exn)
    | Picos.Trigger.Await trigger ->
      Some
        (fun k ->
          let w = get_current_worker () in
          let fiber = w.cur_fiber in
          let task = T_await { fiber; k } in
          if
            not
              (Picos.Fiber.try_suspend fiber trigger w.runner task resume_task)
          then (
            match resume_task trigger w.runner task with
            | () -> ()
            | exception exn -> discontinue k exn
          ))
    | Migrate target ->
      Some
        (fun k ->
          let fiber = (get_current_worker ()).cur_fiber in
          match schedule_from_current_thread target (T_yield { fiber; k }) with
          | () -> ()
          | exception exn -> discontinue k exn)
    | Picos.Computation.Cancel_after _ ->
      Some
        (fun k ->
          discontinue k (Failure "Moonpool: cancel_after is not supported."))
    | _ -> None
  in
  let exnc e =
    let bt = Printexc.get_raw_backtrace () in
    Printexc.raise_with_backtrace e bt
  in
  { retc = Fun.id; exnc; effc }

module For_runner_implementors = struct
  type task = task_full

  let dummy_task = T_start { f = ignore; fiber = _dummy_fiber }

  type nonrec worker_view = worker_view = ..
  type worker_view += No_view = Types_.No_view

  type nonrec worker = worker = {
    runner: t;
    on_exn: exn -> Printexc.raw_backtrace -> unit;
    view: worker_view;
    mutable cur_fiber: fiber;
  }

  let make_worker ?(view = No_view) ?(on_exn = Util_pool_.on_exn) runner :
      worker =
    { runner; on_exn; view; cur_fiber = _dummy_fiber }

  let run_task (w : worker) (task : task) : unit =
    let cur = get_current_worker () in
    if cur.cur_fiber != _dummy_fiber then
      invalid_arg
        "Moonpool: cannot start an event loop (e.g. Moonpool.main or \
         Moonpool_lwt.lwt_main) from inside a task; start it in another thread \
         or domain instead.";
    (match task with
    | T_start { fiber; _ } | T_await { fiber; _ } | T_yield { fiber; _ } ->
      w.cur_fiber <- fiber);
    if cur != w then TLS.set k_cur_worker w;
    (try
       match task with
       | T_start { f; _ } -> Effect.Deep.match_with f () handler
       | T_await { fiber; k } -> Picos.Fiber.resume fiber k
       | T_yield { fiber; k } -> Picos.Fiber.continue fiber k ()
     with e ->
       let bt = Printexc.get_raw_backtrace () in
       (try w.on_exn e bt
        with exn' ->
          Printf.eprintf "moonpool: fatal error: user on_exn raised %s\n%!"
            (Printexc.to_string exn');
          exit 1));
    w.cur_fiber <- _dummy_fiber

  let create ~size ~num_tasks ~shutdown ~schedule
      ?(schedule_local = fun _ t -> schedule t) () : t =
    { size; num_tasks; shutdown; schedule; schedule_local }
end

let dummy : t = Types_.dummy_runner
let get_current_runner = get_current_runner
let get_current_fiber = get_current_fiber
