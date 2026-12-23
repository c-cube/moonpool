open! Moonpool
module RI = Runner.For_runner_implementors

let () = Watchdog.arm ()

type RI.worker_view += My_worker

let n_local = Atomic.make 0
let last_exn : exn option Atomic.t = Atomic.make None

(* a complete runner: [n] threads popping from a shared queue *)
let my_runner n : Runner.t =
  let q = Blocking_queue.create () in
  let threads = ref [] in
  let schedule t =
    try Blocking_queue.push q t with Blocking_queue.Closed -> raise Shutdown
  in
  let schedule_local (w : RI.worker) t =
    (match w.view with
    | My_worker -> ()
    | _ -> assert false);
    Atomic.incr n_local;
    schedule t
  in
  let shutdown ~wait () =
    Blocking_queue.close q;
    if wait then List.iter Thread.join !threads
  in
  let r =
    RI.create ~schedule ~schedule_local ~shutdown
      ~size:(fun () -> n)
      ~num_tasks:(fun () -> Blocking_queue.size q)
      ()
  in
  let loop () =
    let w =
      RI.make_worker ~view:My_worker
        ~on_exn:(fun e _ -> Atomic.set last_exn (Some e))
        r
    in
    try
      while true do
        RI.run_task w (Blocking_queue.pop q)
      done
    with Blocking_queue.Closed -> ()
  in
  threads := List.init n (fun _ -> Thread.create loop ());
  r

let rec fib n =
  if n < 2 then
    n
  else (
    let a = Fut.spawn_on_current_runner (fun () -> fib (n - 1)) in
    let b = fib (n - 2) in
    Fut.await a + b
  )

let k_tls : int Task_local_storage.t = Task_local_storage.create ()

let () =
  let r = my_runner 3 in
  assert (Fut.wait_block_exn (Fut.spawn ~on:r (fun () -> fib 15)) = 610);

  let n = Atomic.make 0 in
  let yielder () =
    for _ = 1 to 100 do
      Atomic.incr n;
      yield ()
    done
  in
  Fut.wait_block_exn
    (Fut.wait_list [ Fut.spawn ~on:r yielder; Fut.spawn ~on:r yielder ]);
  assert (Atomic.get n = 200);

  let tls_ok =
    Fut.spawn ~on:r (fun () ->
        Task_local_storage.set k_tls 42;
        let x = Fut.await (Fut.spawn_on_current_runner (fun () -> 1)) in
        Fut.yield ();
        x + Task_local_storage.get_exn k_tls)
  in
  assert (Fut.wait_block_exn tls_ok = 43);

  Fut.wait_block_exn (Fut.for_ ~on:r 100 (fun _ -> ignore (fib 5 : int)));
  assert (Atomic.get n_local > 0);

  assert (Option.is_none (Runner.get_current_runner ()));
  assert (
    Fut.wait_block_exn
      (Fut.spawn ~on:r (fun () ->
           match Runner.get_current_runner () with
           | Some r' -> r' == r
           | None -> false)));

  Ws_pool.with_ ~num_threads:2 () (fun ws ->
      let x =
        Fut.spawn ~on:r (fun () ->
            Fut.await
              (Fut.spawn ~on:ws (fun () ->
                   1 + Fut.await (Fut.spawn ~on:r (fun () -> 1)))))
      in
      assert (Fut.wait_block_exn x = 2));

  Ws_pool.with_ ~num_threads:2 () (fun ws ->
      Fifo_pool.with_ ~num_threads:2 () (fun fifo ->
          let on r' =
            match Runner.get_current_runner () with
            | Some x -> x == r'
            | None -> false
          in
          let hop r' =
            Runner.migrate_to r';
            assert (on r');
            assert (Task_local_storage.get_exn k_tls = 7)
          in
          let dead = my_runner 1 in
          Runner.shutdown dead;
          Fut.wait_block_exn
            (Fut.spawn ~on:r (fun () ->
                 Task_local_storage.set k_tls 7;
                 hop ws;
                 hop fifo;
                 hop r;
                 hop r;
                 let x =
                   Runner.with_migrate_to ws (fun () ->
                       assert (on ws);
                       assert (Task_local_storage.get_exn k_tls = 7);
                       21)
                 in
                 assert (x = 21 && on r);
                 (match
                    Runner.with_migrate_to fifo (fun () ->
                        assert (on fifo);
                        failwith "oops")
                  with
                 | () -> assert false
                 | exception Failure _ -> assert (on r));
                 (match
                    Runner.with_migrate_to dead (fun () -> assert false)
                  with
                 | () -> assert false
                 | exception Shutdown -> assert (on r));
                 (match Runner.migrate_to dead with
                 | () -> assert false
                 | exception Shutdown -> ());
                 assert (on r)))));

  Runner.run_async r (fun () -> failwith "boom");
  while Atomic.get last_exn = None do
    Thread.delay 0.001
  done;
  assert (Atomic.get last_exn = Some (Failure "boom"));

  Runner.shutdown r;
  (match Runner.run_async r ignore with
  | () -> assert false
  | exception Shutdown -> ());
  print_endline "ok"
