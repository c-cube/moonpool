(** Utils for pools *)

val num_threads : ?num_threads:int -> use_main_domain:bool -> unit -> int
(** Number of threads a pool should have.
    @param num_threads user-specified number of threads *)

val on_exn : exn -> Printexc.raw_backtrace -> unit
(** Default exn handler *)

val default_thread_init_exit_ : dom_id:int -> t_id:int -> unit -> unit
(** No-op default for [on_init_thread]/[on_exit_thread] *)

type ('a, 'b) create_args =
  ?on_init_thread:(dom_id:int -> t_id:int -> unit -> unit) ->
  ?on_exit_thread:(dom_id:int -> t_id:int -> unit -> unit) ->
  ?on_exn:(exn -> Printexc.raw_backtrace -> unit) ->
  ?num_threads:int ->
  ?use_main_domain:bool ->
  ?name:string ->
  'a
(** Shared shape of the [create] argument list used by pool implementations. *)

val spawn_workers :
  ?name:string ->
  on_init_thread:(dom_id:int -> t_id:int -> unit -> unit) ->
  on_exit_thread:(dom_id:int -> t_id:int -> unit -> unit) ->
  num_threads:int ->
  use_main_domain:bool ->
  (int -> unit) ->
  Thread.t array
(** [spawn_workers ~num_threads loop] starts [num_threads] threads across
    domains, thread [i] running [loop i] with signals blocked, between
    [on_init_thread] and [on_exit_thread]. If [on_init_thread] raises,
    [on_exit_thread] is not called. If [not use_main_domain], domain [0] is
    skipped unless it is the only one. *)
