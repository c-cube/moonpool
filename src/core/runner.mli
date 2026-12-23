(** Interface for runners.

    This provides an abstraction for running tasks in the background, which is
    implemented by various thread pools.
    @since 0.3 *)

type fiber = Picos.Fiber.t
type task = unit -> unit

type t
(** A runner.

    If a runner is no longer needed, {!shutdown} can be used to signal all
    worker threads in it to stop (after they finish their work), and wait for
    them to stop.

    The threads are distributed across a fixed domain pool (whose size is
    determined by {!Domain.recommended_domain_count} on OCaml 5, and simple the
    single runtime on OCaml 4). *)

val size : t -> int
(** Number of threads/workers. *)

val num_tasks : t -> int
(** Current number of tasks. This is at best a snapshot, useful for metrics and
    debugging. *)

val shutdown : t -> unit
(** Shutdown the runner and wait for it to terminate. Idempotent. *)

val shutdown_without_waiting : t -> unit
(** Shutdown the pool, and do not wait for it to terminate. Idempotent. *)

exception Shutdown

val run_async : ?fiber:fiber -> t -> task -> unit
(** [run_async pool f] schedules [f] for later execution on the runner in one of
    the threads. [f()] will run on one of the runner's worker threads/domains.
    @param fiber if provided, run the task with this initial fiber data
    @raise Shutdown if the runner was shut down before [run_async] was called.
*)

val run_wait_block : ?fiber:fiber -> t -> (unit -> 'a) -> 'a
(** [run_wait_block pool f] schedules [f] for later execution on the pool, like
    {!run_async}. It then blocks the current thread until [f()] is done
    executing, and returns its result. If [f()] raises an exception, then
    [run_wait_block pool f] will raise it as well.

    {b NOTE} be careful with deadlocks (see notes in {!Fut.wait_block} about the
    required discipline to avoid deadlocks).
    @raise Shutdown if the runner was already shut down *)

val migrate_to : t -> unit
(** [migrate_to r] suspends the current task and resumes it on [r]. Must be
    called from inside a task.
    @raise Shutdown if [r] was shut down; the task then stays where it was.
    @since NEXT_RELEASE *)

val with_migrate_to : t -> (unit -> 'a) -> 'a
(** [with_migrate_to r f] migrates the current task to [r] (see {!migrate_to}),
    runs [f ()] there, then migrates the task back to the runner it was on,
    before returning the result of [f ()] or re-raising its exception. If the
    task is already on [r] this is just [f ()]. Must be called from inside a
    task.
    @since NEXT_RELEASE *)

val dummy : t
(** Runner that fails when scheduling tasks on it. Calling {!run_async} on it
    will raise Failure.
    @since 0.6 *)

(** {2 Implementing runners} *)

(** This module is specifically intended for users who implement their own
    runners. Regular users of Moonpool should not need to look at it.

    A runner is responsible for maintaining a set of tasks to be run, and
    processing them using {!run_task} on one or more {!worker}. A very simple
    version, similar to {!Fifo_pool}, would look like:
    {[
      let w = make_worker runner in
      try
        while true do
          run_task w (Bb_queue.pop q)
        done
      with Bb_queue.Closed -> ()
    ]} *)
module For_runner_implementors : sig
  type task
  (** A task scheduled on the runner. Run it with {!run_task}. *)

  val dummy_task : task
  (** Placeholder, never to be run. *)

  type worker_view = ..
  (** Runner-specific data attached to a worker. *)

  type worker_view += No_view

  type worker = private {
    runner: t;
    mutable on_exn: exn -> Printexc.raw_backtrace -> unit;
        (** Called on exceptions escaping a task. Must not raise. *)
    mutable view: worker_view;
    mutable cur_fiber: fiber;  (** Managed by {!run_task}. *)
  }
  (** State of a worker thread. Each worker must only be used by one thread at a
      time. *)

  val make_worker :
    ?view:worker_view ->
    ?on_exn:(exn -> Printexc.raw_backtrace -> unit) ->
    t ->
    worker

  val set_view : worker -> worker_view -> unit
  val set_on_exn : worker -> (exn -> Printexc.raw_backtrace -> unit) -> unit

  val run_task : worker -> task -> unit
  (** [run_task w task] runs [task] on the current thread, handling effects
      ([await], [yield], spawning…) by scheduling continuations on [w.runner].
      @raise Invalid_argument
        if called from inside a task (i.e. from inside another [run_task] on the
        same thread), e.g. when running {!Moonpool.main} inside a task. Start
        such event loops in another thread or domain instead. *)

  val create :
    size:(unit -> int) ->
    num_tasks:(unit -> int) ->
    shutdown:(wait:bool -> unit -> unit) ->
    schedule:(task -> unit) ->
    ?schedule_local:(worker -> task -> unit) ->
    unit ->
    t
  (** Create a new runner. [schedule] must be thread-safe, must not run the task
      immediately, and must raise {!Shutdown} if it refuses the task. It can be
      called from any thread, including from trigger callbacks.
      [schedule_local w task] (default: [schedule task]) is only called on the
      thread of [w], one of this runner's workers, inside [run_task w]. *)
end

val get_current_runner : unit -> t option
(** Access the current runner. This returns [Some r] if called from inside a
    task running on [r], and [None] otherwise.
    @since 0.5 *)

val get_current_fiber : unit -> fiber option
(** The fiber of the current task, or [None] if called from outside a task. *)
