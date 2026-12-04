open TinysolLib.Main
open TinysolLib.Sysstate
open TinysolLib.Utils
open TinysolLib.Cli
open TinysolLib.Prettyprint
open TinysolLib.Typechecker
;;

match Array.length(Sys.argv) with
(* parse_cmd *) 
  2 when Sys.argv.(1)="parse_cmd" -> (match read_line() with
      Some s when s<>"" -> s |> parse_cmd |> string_of_cmd |> print_string
    | _ -> print_newline())
(* exec_cmd *)
| 3 when Sys.argv.(1)="exec_cmd" -> (match read_line() with
    | Some s when s<>"" -> s |> parse_cmd |> blockify_cmd (* TODO: enumify? *)
      |> fun c -> trace_cmd (int_of_string Sys.argv.(2)) c 
      (push_callstack {callee="0xC"; callee_fun = Constr([], Skip, NonPayable); locals=[];} init_sysstate)
      |> string_of_trace |> print_string
    | _ -> print_newline())
(* parse_contract *) 
| 2 when Sys.argv.(1)="parse" -> (match read_line() with
    | Some s when s<>"" -> s |> parse_contract |> preprocess_contract |> string_of_contract |> print_string
    | _ -> print_newline())
| 3 when Sys.argv.(1)="parse" -> (match read_file Sys.argv.(2) with
      "" -> print_newline()
    | s -> s |> parse_contract |> preprocess_contract |> string_of_contract |> print_string)
(* typecheck contract*)
| 2 when Sys.argv.(1)="typecheck" -> (match read_line() with
    | Some s when s<>"" -> s |> parse_contract |> preprocess_contract |> typecheck_contract 
             |> string_of_typecheck_result |> print_endline 
    | _ -> print_newline())
| 3 when Sys.argv.(1)="typecheck" -> (
    (* the other contracts in the file are used to typecheck calls to their functions *)
    let cl = contract_names_in_file Sys.argv.(2)
      |> List.map (fun cn -> read_contract_in_file cn Sys.argv.(2) |> parse_contract |> preprocess_contract) in
    List.iter (fun c -> 
      c |> typecheck_contract ~others:cl |> string_of_typecheck_result |> print_endline) cl
    ) 
(* unittest *)
| 3 when Sys.argv.(1)="unittest" ->
  Sys.argv.(2) |> read_lines 
  |> List.filter (fun s -> not (is_empty_or_comment s)) 
  |> List.map parse_cli_cmd 
  |> fun l -> snd (exec_cli_cmd_list true l (init_sysstate))
  |> string_of_sysstate [] |> print_string
(* test: runs Forge test files *)
| n when n >= 3 && Sys.argv.(1)="test" ->
  let files = Array.to_list (Array.sub Sys.argv 2 (n-2)) in
  let ok = List.fold_left (fun ok f -> TinysolLib.Forgetest.run_file f && ok) true files in
  exit (if ok then 0 else 1)
(* wrong usage *)      
| _ -> print_string "Usage:
  dune exec tinysol parse_cmd         : parses cmd in stdin
  dune exec tinysol exec_cmd <n>      : executes n_steps of cmd in stdin
  dune exec tinysol parse [<file>]    : parses contract in file or stdin
  dune exec tinysol typecheck [<file>]: typechecks contract in file or stdin
  dune exec tinysol unittest <file>   : executes CLI commands from file 
  dune exec tinysol test <file.t.sol>...: runs Forge test files
"
