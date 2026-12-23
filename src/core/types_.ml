module TLS = Thread_local_storage
module Domain_pool_ = Moonpool_dpool

type task = unit -> unit
type fiber = Picos.Fiber.t
type 'a eff_kont = ('a, unit) Effect.Deep.continuation

type task_full =
  | T_start of {
      fiber: fiber;
      f: unit -> unit;
    }
  | T_await of {
      fiber: fiber;
      k: Exn_bt.t option eff_kont;
    }
  | T_yield of {
      fiber: fiber;
      k: unit eff_kont;
    }

type worker_view = ..
type worker_view += No_view

type runner = {
  schedule: task_full -> unit;
  schedule_local: worker -> task_full -> unit;
  shutdown: wait:bool -> unit -> unit;
  size: unit -> int;
  num_tasks: unit -> int;
}

and worker = {
  runner: runner;
  on_exn: exn -> Printexc.raw_backtrace -> unit;
  view: worker_view;
  mutable cur_fiber: fiber;
      (** The current fiber, or {!_dummy_fiber} if nothing is running on the
          worker *)
}

let _dummy_computation : Picos.Computation.packed =
  let c = Picos.Computation.create () in
  Picos.Computation.cancel c (Failure "dummy fiber") (Printexc.get_callstack 0);
  Picos.Computation.Packed c

let _dummy_fiber = Picos.Fiber.create_packed ~forbid:true _dummy_computation

let dummy_runner : runner =
  {
    schedule = (fun _ -> failwith "Runner.dummy: cannot actually run tasks");
    schedule_local =
      (fun _ _ -> failwith "Runner.dummy: cannot actually run tasks");
    shutdown = (fun ~wait:_ () -> ());
    size = (fun () -> 0);
    num_tasks = (fun () -> 0);
  }

let dummy_worker : worker =
  {
    runner = dummy_runner;
    on_exn = (fun _ _ -> ());
    view = No_view;
    cur_fiber = _dummy_fiber;
  }

(* the thread's worker, kept between tasks: use [cur_fiber] to tell whether a
   task is running *)
let k_cur_worker : worker TLS.t = TLS.create ()

let[@inline] get_current_worker () : worker =
  try TLS.get_exn k_cur_worker with TLS.Not_set -> dummy_worker

let[@inline] get_current_runner () : runner option =
  let w = get_current_worker () in
  if w.cur_fiber != _dummy_fiber then
    Some w.runner
  else
    None

let[@inline] get_current_fiber () : fiber option =
  let f = (get_current_worker ()).cur_fiber in
  if f != _dummy_fiber then
    Some f
  else
    None

let error_get_current_fiber_ =
  "Moonpool: get_current_fiber was called outside of a fiber."

let[@inline] get_current_fiber_exn () : fiber =
  let f = (get_current_worker ()).cur_fiber in
  if f != _dummy_fiber then
    f
  else
    failwith error_get_current_fiber_
