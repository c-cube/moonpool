(* Micro-benchmarks of the scheduler: cost per operation, in time and in
   allocated words. Run with [-list] to see the operations, [-only a,b] to pick
   some of them, and [-jsonl FILE] (or [$MOONPOOL_BENCH_JSONL]) to record the
   results, see {!Bench_jsonl}. *)

open Moonpool

(* number of tasks spawned by [fib_await x] *)
let rec n_fib_tasks x =
  if x <= 1 then
    1
  else
    1 + n_fib_tasks (x - 1) + n_fib_tasks (x - 2)

let rec fib_await ~on x : int Fut.t =
  if x <= 1 then
    Fut.spawn ~on (fun () -> 1)
  else
    Fut.spawn ~on (fun () ->
        let a = fib_await ~on (x - 1) in
        let b = fib_await ~on (x - 2) in
        Fut.await a + Fut.await b)

type op = {
  name: string;
  n: int;  (** number of operations *)
  scales: bool;  (** whether [-scale] applies to [n] *)
  run: n:int -> ((unit -> unit) -> unit) -> unit;
      (** [run ~n measure] sets up the runners, calls [measure f] where [f] does
          the [n] operations, and tears the runners down *)
}

let with_main f = Moonpool.main (fun r -> f r)

let with_pool create f =
  let r = create () in
  Fun.protect ~finally:(fun () -> Runner.shutdown r) (fun () -> f r)

let fifo n () = Fifo_pool.create ~num_threads:n ()
let ws n () = Ws_pool.create ~num_threads:n ()

(* [fib_await x] on a new pool, from outside of it; one op = one task *)
let fib_on name create ~x =
  {
    name;
    n = n_fib_tasks x;
    scales = false;
    run =
      (fun ~n:_ measure ->
        with_pool create (fun r ->
            measure (fun () ->
                ignore (Fut.wait_block_exn (fib_await ~on:r x) : int))));
  }

let ops : op list =
  [
    {
      name = "main.run_async";
      n = 2_000_000;
      scales = true;
      run =
        (fun ~n measure ->
          with_main (fun r ->
              measure (fun () ->
                  let c = ref 0 in
                  for _ = 1 to n / 1000 do
                    for _ = 1 to 1000 do
                      Runner.run_async r (fun () -> incr c)
                    done;
                    yield ()
                  done;
                  while !c < n / 1000 * 1000 do
                    yield ()
                  done)));
    };
    {
      name = "main.yield";
      n = 2_000_000;
      scales = true;
      run =
        (fun ~n measure ->
          with_main (fun _ ->
              measure (fun () ->
                  for _ = 1 to n do
                    yield ()
                  done)));
    };
    {
      name = "main.spawn_await";
      n = 2_000_000;
      scales = true;
      run =
        (fun ~n measure ->
          with_main (fun r ->
              measure (fun () ->
                  for _ = 1 to n do
                    ignore (Fut.await (Fut.spawn ~on:r (fun () -> 1)) : int)
                  done)));
    };
    {
      name = "main.fib_await";
      n = n_fib_tasks 25;
      scales = false;
      run =
        (fun ~n:_ measure ->
          with_main (fun r ->
              measure (fun () -> ignore (Fut.await (fib_await ~on:r 25) : int))));
    };
    {
      name = "main->fifo1.spawn_await";
      n = 100_000;
      scales = true;
      run =
        (fun ~n measure ->
          with_pool (fifo 1) (fun bg ->
              with_main (fun _ ->
                  measure (fun () ->
                      for _ = 1 to n do
                        ignore
                          (Fut.await (Fut.spawn ~on:bg (fun () -> 1)) : int)
                      done))));
    };
    fib_on "fifo1.fib_await" (fifo 1) ~x:25;
    fib_on "fifo4.fib_await" (fifo 4) ~x:25;
    fib_on "ws1.fib_await" (ws 1) ~x:27;
    fib_on "ws4.fib_await" (ws 4) ~x:27;
    fib_on "ws8.fib_await" (ws 8) ~x:27;
    {
      name = "ws1.yield";
      n = 1_000_000;
      scales = true;
      run =
        (fun ~n measure ->
          with_pool (ws 1) (fun r ->
              measure (fun () ->
                  Runner.run_wait_block r (fun () ->
                      for _ = 1 to n do
                        yield ()
                      done))));
    };
  ]

let run_op ~scale (op : op) : unit =
  let n =
    if op.scales then
      max 1 (int_of_float (float op.n *. scale))
    else
      op.n
  in
  op.run ~n (fun f ->
      let (), sample = Bench_jsonl.measure f in
      Printf.printf "%-26s %9.1f ns/op %9.1f cpu ns/op %7.1f words/op\n%!"
        op.name
        (sample.time_s *. 1e9 /. float n)
        (sample.cpu_s *. 1e9 /. float n)
        (sample.minor_words /. float n);
      Bench_jsonl.emit ~bench:"micro"
        ~params:[ "op", `String op.name ]
        ~metrics:(Bench_jsonl.metrics_per_op ~n sample)
        ())

let () =
  let only = ref [] in
  let scale = ref 1. in
  let list = ref false in
  let opts =
    [
      ( "-only",
        Arg.String (fun s -> only := String.split_on_char ',' s @ !only),
        " comma-separated operations to run (default: all)" );
      "-scale", Arg.Set_float scale, " multiply the number of operations";
      "-list", Arg.Set list, " list operations";
      Bench_jsonl.arg_spec;
    ]
    |> Arg.align
  in
  Arg.parse opts ignore "micro [options]";
  if !list then
    List.iter (fun op -> print_endline op.name) ops
  else (
    List.iter
      (fun name ->
        if not (List.exists (fun op -> op.name = name) ops) then (
          Printf.eprintf "unknown operation %S\n" name;
          exit 2
        ))
      !only;
    List.iter
      (fun op ->
        if !only = [] || List.mem op.name !only then run_op ~scale:!scale op)
      ops
  )
