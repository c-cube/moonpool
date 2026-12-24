module RI = Runner.For_runner_implementors

let main' ?(block_signals = false) () (f : Runner.t -> 'a) : 'a =
  if block_signals then Signals_.ignore_signals_ ();
  let q : RI.task Bb_queue.t = Bb_queue.create () in
  let schedule t =
    try Bb_queue.push q t with Bb_queue.Closed -> raise Runner.Shutdown
  in
  let runner =
    RI.create ~schedule
      ~shutdown:(fun ~wait:_ () -> Bb_queue.close q)
      ~size:(fun () -> 1)
      ~num_tasks:(fun () -> Bb_queue.size q)
      ()
  in
  let first_exn : Exn_bt.t option Atomic.t = Atomic.make None in
  let on_exn e bt =
    if Atomic.compare_and_set first_exn None (Some (Exn_bt.make e bt)) then
      Bb_queue.close q
    else
      Util_pool_.on_exn e bt
  in
  let w = RI.make_worker ~on_exn runner in
  let fut = Fut.spawn ~on:runner (fun () -> f runner) in
  Fut.on_result fut (fun _ -> Bb_queue.close q);
  (try
     while true do
       RI.run_task w (Bb_queue.pop q)
     done
   with Bb_queue.Closed -> ());
  Option.iter Exn_bt.raise (Atomic.get first_exn);
  match Fut.peek fut with
  | Some (Ok x) -> x
  | Some (Error ebt) -> Exn_bt.raise ebt
  | None -> assert false

let main f = main' () f ~block_signals:false
