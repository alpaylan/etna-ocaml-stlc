(* stlc-replay: the `test` capability. Reads a file holding the inputs as
   one s-expression list, (s1 s2 ...), where each element is one case in
   stlc-sampler's format — one STLC term — and runs the property over
   every case in order, stopping at the first failure. Prints one JSON
   line on stdout, like the solve runner does, and always exits 0. *)

open Stlc.Spec_qcheck

type sexp = Atom of string | List of sexp list

exception Parse_error of string

(* A small hand-written reader: the case format is only parentheses,
   atoms, and integers, so a tokenizer suffices. It accepts both
   spellings a case can arrive in: the bare term stlc-sampler and
   etna.toml's witnesses use, and the one-element tuple (e) a framework
   may print for a one-argument property. Types likewise come as TBool
   or (TBool), TFun t1 t2 or (TFun t1 t2). *)
let parse_sexps (s : string) : sexp list =
  let n = String.length s in
  let pos = ref 0 in
  let is_space c = c = ' ' || c = '\t' || c = '\n' || c = '\r' in
  let skip_spaces () =
    while !pos < n && is_space s.[!pos] do
      incr pos
    done
  in
  let rec one () =
    if !pos >= n then raise (Parse_error "unexpected end of input");
    skip_spaces ();
    if !pos >= n then raise (Parse_error "unexpected end of input");
    let c = s.[!pos] in
    if c = '(' then begin
      incr pos;
      list []
    end
    else if c = ')' then raise (Parse_error "unexpected )")
    else begin
      let start = !pos in
      while
        !pos < n
        && not (is_space s.[!pos])
        && s.[!pos] <> '('
        && s.[!pos] <> ')'
      do
        incr pos
      done;
      Atom (String.sub s start (!pos - start))
    end
  and list acc =
    skip_spaces ();
    if !pos >= n then raise (Parse_error "unclosed (");
    if s.[!pos] = ')' then begin
      incr pos;
      List (List.rev acc)
    end
    else begin
      let x = one () in
      list (x :: acc)
    end
  in
  let rec all acc =
    skip_spaces ();
    if !pos >= n then List.rev acc
    else begin
      let x = one () in
      all (x :: acc)
    end
  in
  all []

let rec as_typ (x : sexp) : Stlc.Impl.typ =
  match x with
  | Atom "TBool" -> Stlc.Impl.TBool
  | List [ t ] -> as_typ t
  | List [ Atom "TFun"; t1; t2 ] -> Stlc.Impl.TFun (as_typ t1, as_typ t2)
  | _ -> failwith "not a type"

let rec as_expr (x : sexp) : Stlc.Impl.expr =
  match x with
  | List [ Atom "Var"; Atom n ] -> (
      match int_of_string_opt n with
      | Some i -> Stlc.Impl.Var i
      | None -> failwith ("not an integer: " ^ n))
  | List [ Atom "Bool"; Atom "#t" ] -> Stlc.Impl.Bool true
  | List [ Atom "Bool"; Atom "#f" ] -> Stlc.Impl.Bool false
  | List [ Atom "Abs"; t; e ] -> Stlc.Impl.Abs (as_typ t, as_expr e)
  | List [ Atom "App"; e1; e2 ] -> Stlc.Impl.App (as_expr e1, as_expr e2)
  (* The one-element tuple (e): the argument tuple a framework may print
     for a one-argument property. *)
  | List [ e ] -> as_expr e
  | _ -> failwith "not a term"

(* Print a case back the way it came in, so a counterexample is exactly
   one case in the format the inputs were written. *)
let rec print_sexp (x : sexp) : string =
  match x with
  | Atom s -> s
  | List xs -> "(" ^ String.concat " " (List.map print_sexp xs) ^ ")"

(* One case's verdict: Pass, Discard (its precondition, typechecking,
   failed), or Fail. The pred_* cores are shared with the QCheck solve
   runner, so a replay exercises the very property the trial ran. *)
let eval_case property (case : sexp) : [ `Pass | `Discard | `Fail ] =
  let e =
    try as_expr case with Failure msg -> failwith (property ^ ": " ^ msg)
  in
  let r =
    match property with
    | "SinglePreserve" -> pred_SinglePreserve e
    | "MultiPreserve" -> pred_MultiPreserve e
    | _ -> failwith (property ^ ": unknown property")
  in
  match r with None -> `Discard | Some true -> `Pass | Some false -> `Fail

let run_cases property (cases : sexp list) =
  let passed = ref 0 in
  let discarded = ref 0 in
  let start = Unix.gettimeofday () in
  let result =
    let rec loop = function
      | [] -> `Done
      | c :: rest -> (
          match eval_case property c with
          | `Pass ->
              incr passed;
              loop rest
          | `Discard ->
              incr discarded;
              loop rest
          | `Fail -> `FoundBug c)
    in
    loop cases
  in
  let elapsed_ns =
    int_of_float ((Unix.gettimeofday () -. start) *. 1_000_000_000.)
  in
  (result, !passed, !discarded, elapsed_ns)

let () =
  if Array.length Sys.argv < 3 then begin
    Printf.eprintf "Usage: %s <tests> <property>\n" Sys.argv.(0);
    Printf.eprintf
      "Tests should be a file holding the inputs as one s-expression list, or the list itself.\n";
    flush stderr;
    exit 2
  end;
  let inputs = Sys.argv.(1) in
  let property = Sys.argv.(2) in
  let read path =
    let ic = open_in path in
    let n = in_channel_length ic in
    let s = really_input_string ic n in
    close_in ic;
    s
  in
  let text = if Sys.file_exists inputs then read inputs else inputs in
  try
    let cases =
      match parse_sexps text with
      | [ List xs ] -> xs
      | _ -> failwith "the inputs must be exactly one s-expression list"
    in
    let result, passed, discarded, elapsed_ns = run_cases property cases in
    let tests = passed + discarded in
    (match result with
    | `Done ->
        Printf.printf
          "{\"status\":\"passed\",\"tests\":%d,\"discarded\":%d,\"time\":\"%dns\"}\n"
          tests discarded elapsed_ns
    | `FoundBug cex ->
        Printf.printf
          "{\"status\":\"found_bug\",\"tests\":%d,\"discarded\":%d,\"time\":\"%dns\",\"counterexample\":\"%s\"}\n"
          (tests + 1)
          discarded elapsed_ns
          (String.escaped (print_sexp cex)));
    flush stdout
  with e ->
    Printf.printf
      "{\"status\":\"aborted\",\"tests\":0,\"discarded\":0,\"time\":\"0ns\",\"error\":\"%s\"}\n"
      (String.escaped (Printexc.to_string e));
    flush stdout
