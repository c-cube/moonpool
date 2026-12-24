let on_exn exn bt =
  Printf.eprintf "moonpool: uncaught exception in handler:\n%s\n%s\n%!"
    (Printexc.to_string exn)
    (Printexc.raw_backtrace_to_string bt)

let default_thread_init_exit_ ~dom_id:_ ~t_id:_ () = ()

type ('a, 'b) create_args =
  ?on_init_thread:(dom_id:int -> t_id:int -> unit -> unit) ->
  ?on_exit_thread:(dom_id:int -> t_id:int -> unit -> unit) ->
  ?on_exn:(exn -> Printexc.raw_backtrace -> unit) ->
  ?num_threads:int ->
  ?use_main_domain:bool ->
  ?name:string ->
  'a

let num_threads ?num_threads ~use_main_domain () : int =
  let n_domains = Moonpool_dpool.max_number_of_domains () in

  (* number of threads to run *)
  let num_threads =
    match num_threads with
    | Some j -> max 1 j
    | None when use_main_domain || n_domains = 1 -> n_domains
    | None -> n_domains - 1
  in

  num_threads

let worker_thread_ ?name ~on_init_thread ~on_exit_thread ~dom_id idx loop () =
  Signals_.ignore_signals_ ();
  let t_id = Thread.id @@ Thread.self () in
  on_init_thread ~dom_id ~t_id ();
  Option.iter
    (fun name ->
      Tracing_.set_thread_name (Printf.sprintf "%s.worker.%d" name idx))
    name;
  let finally () =
    Moonpool_dpool.decr_on dom_id;
    on_exit_thread ~dom_id ~t_id ()
  in
  Fun.protect ~finally (fun () -> loop idx)

let spawn_workers ?name ~on_init_thread ~on_exit_thread ~num_threads
    ~use_main_domain (loop : int -> unit) : Thread.t array =
  let num_domains = Moonpool_dpool.max_number_of_domains () in
  (* start threads on domains [base_offset..] *)
  let base_offset =
    if use_main_domain || num_domains = 1 then
      0
    else
      1
  in
  let num_domains = num_domains - base_offset in

  (* make sure we don't bias towards the first domain(s) *)
  let offset = Random.int num_domains in

  (* temporary queue used to obtain thread handles from domains
     on which the threads are started. *)
  let receive_threads = Bb_queue.create () in

  for i = 0 to num_threads - 1 do
    let dom_id = base_offset + ((offset + i) mod num_domains) in
    Moonpool_dpool.run_on dom_id (fun () ->
        let th =
          Thread.create
            (worker_thread_ ?name ~on_init_thread ~on_exit_thread ~dom_id i loop)
            ()
        in
        Bb_queue.push receive_threads (i, th))
  done;

  (* receive the newly created threads back from domains *)
  let threads = Array.make num_threads (Thread.self ()) in
  for _j = 1 to num_threads do
    let i, th = Bb_queue.pop receive_threads in
    threads.(i) <- th
  done;
  threads
