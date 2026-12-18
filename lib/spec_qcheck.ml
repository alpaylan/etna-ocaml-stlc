open Impl
open Spec
open QCheck2
open QCheck2.Test
open QCheck2.Gen

type test_result = {
  generated : int; (* Number of tests generated *)
  discards : int; (* Number of precondition discards *)
  passed : bool; (* Whether the test passed *)
  elapsed_s : float; (* Time taken for the test in microseconds *)
  counterexample : string option; (* The falsified case QCheck2 reports, printed like stlc-sampler prints one *)
}

(** The pred_* functions are the properties' cores, shared with the
    `test` runner (stlc-replay) that replays recorded counterexamples:
    None = the precondition (the term must typecheck) failed, so the
    case counts as discarded, Some b = the check's verdict on a case
    that satisfied its precondition. *)

(** -- Preservation properties *)
let pred_SinglePreserve e =
  match mt e with
  | None -> None
  | Some t -> Some (mtypeCheck (pstep e) t)

let pred_MultiPreserve e =
  match mt e with
  | None -> None
  | Some t -> Some (mtypeCheck (multistep 40 pstep e) t)

(** Turn a pred_* into a QCheck2 property: a failed precondition becomes
    a QCheck2 assumption, so the case is discarded rather than failed. *)
let of_pred f x =
  match f x with
  | None -> assume false; true
  | Some b -> b

(** All these properties are generalized on the specific QCheck generator *)
let make ~name gen f ~print ~seed =
  let start_time = ref 0. in
  let end_time = ref 0. in
  fun () ->
    (* QCheck2.make_cell silently runs 0 iterations when
       count > max_int - 200 — internal `count + 200` overflow inside
       check_cell. max_int - 200 is the largest safe value (≈4.6×10^18
       tests on 64-bit), effectively infinite, so etna's wall-clock
       --timeout governs trial duration instead of a count cap. *)
    ( make_cell ~name ~count:(max_int - 200) gen f |> fun c ->
      start_time := Unix.gettimeofday ();
      check_cell c ~rand:(Random.State.make [| seed |]) )
    |> fun result ->
    end_time := Unix.gettimeofday ();
    let elapsed_s = !end_time -. !start_time in
    let open QCheck2.TestResult in
    (* The counterexample is QCheck2's own: for a falsified property the
       shrunk case (the head of the instances it recorded, which it
       prepends on every shrink step), for an exceptional one the case
       that raised. It is printed exactly the way stlc-sampler prints
       a case, so stlc-replay can read it back. *)
    let counterexample =
      match get_state result with
      | Failed { instances } -> (
          match instances with
          | { instance; _ } :: _ -> Some (print instance)
          | [] -> None)
      | Error { instance = { instance; _ }; _ } -> Some (print instance)
      | Failed_other _ | Success -> None
    in
    {
      generated = get_count_gen result;
      discards = get_count_gen result - get_count result;
      passed = is_success result;
      elapsed_s;
      counterexample;
    }

let int = nat_small

(** -- Preservation properties *)
let prop_Q_SinglePreserve gen seed =
  make ~name:"Q_SinglePreserve" gen (of_pred pred_SinglePreserve)
    ~print:to_string
    ~seed

let prop_Q_MultiPreserve gen seed =
  make ~name:"Q_MultiPreserve" gen (of_pred pred_MultiPreserve)
    ~print:to_string
    ~seed
