(** Benchmark results, appended as JSON lines to [$MOONPOOL_BENCH_JSONL] or
    [-jsonl FILE]. Read by [benchs/tools/]. *)

let file =
  ref
    (match Sys.getenv_opt "MOONPOOL_BENCH_JSONL" with
    | Some "" -> None
    | x -> x)

let arg_spec =
  "-jsonl", Arg.String (fun f -> file := Some f), " append results to this file"

(** [metrics] are lower-is-better; non-finite ones are dropped *)
let emit ~bench ~(params : (string * Yojson.Basic.t) list)
    ~(metrics : (string * float) list) () : unit =
  Option.iter
    (fun file ->
      let metrics =
        List.filter_map
          (fun (k, f) ->
            if Float.is_finite f then
              Some (k, `Float f)
            else
              None)
          metrics
      in
      let oc =
        open_out_gen [ Open_append; Open_creat; Open_wronly ] 0o644 file
      in
      Yojson.Basic.to_channel oc
        (`Assoc
           [
             "v", `Int 1;
             "bench", `String bench;
             "ocaml", `String Sys.ocaml_version;
             "params", `Assoc params;
             "metrics", `Assoc metrics;
           ]);
      output_char oc '\n';
      close_out oc)
    !file

type sample = {
  time_s: float;
  cpu_s: float;
  minor_words: float;
  major_words: float;
}

let cpu_now () =
  let t = Unix.times () in
  t.tms_utime +. t.tms_stime

(** [Gc.full_major] (not timed) so the other domains' counters are up to date *)
let measure (f : unit -> 'a) : 'a * sample =
  Gc.full_major ();
  let s0 = Gc.quick_stat () in
  let c0 = cpu_now () in
  let t0 = Unix.gettimeofday () in
  let x = f () in
  let t1 = Unix.gettimeofday () in
  let c1 = cpu_now () in
  Gc.full_major ();
  let s1 = Gc.quick_stat () in
  ( x,
    {
      time_s = t1 -. t0;
      cpu_s = c1 -. c0;
      minor_words = s1.minor_words -. s0.minor_words;
      major_words = s1.major_words -. s0.major_words;
    } )

let metrics s =
  [
    "time_s", s.time_s;
    "cpu_s", s.cpu_s;
    "minor_words", s.minor_words;
    "major_words", s.major_words;
  ]

let metrics_per_op ~n s =
  let n = float n in
  [
    "ns_per_op", s.time_s *. 1e9 /. n;
    "cpu_ns_per_op", s.cpu_s *. 1e9 /. n;
    "words_per_op", s.minor_words /. n;
    "major_words_per_op", s.major_words /. n;
  ]
