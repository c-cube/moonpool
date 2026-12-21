open! Moonpool

let () = Watchdog.arm ()

(* running an event loop (here [Moonpool.main]) from inside a task would nest
   [run_task] on the same thread; it must fail explicitly *)
let () =
  Fifo_pool.with_ ~num_threads:1 () (fun p ->
      let fut = Fut.spawn ~on:p (fun () -> Moonpool.main (fun _ -> 1)) in
      match Fut.wait_block fut with
      | Error (Invalid_argument _, _) -> print_endline "ok"
      | Ok _ -> failwith "expected Invalid_argument"
      | Error (e, _) -> raise e)
