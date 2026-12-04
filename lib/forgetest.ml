(******************************************************************************)
(*          Running (a subset of) Forge test contracts with tinysol           *)
(******************************************************************************)

(*
  A Forge test file (e.g. contracts/Bank.t.sol) is executed by both
  `forge test` and `tinysol test`, so that the results can be compared.

  The test contract is the contract in the file that inherits (from Test).
  As in Forge, for each function test*:
    1. the test contract is deployed at test_addr, and its state variable
       initializers are evaluated;
    2. setUp() is executed (if present);
    3. the test function is executed.
  A test passes if no assertion fails and no call reverts unexpectedly.

  Each top-level statement of a test function is executed with the tinysol
  semantics, in a frame whose callee is the test contract (or the pranked
  address), so calls from the test are internal calls, as in the EVM.
  See README.md for the supported subset.
*)

open Ast
open Sysstate
open Utils
open Main
open Test_ast
open Prettyprint

exception Test_failure of string  (* the test fails *)
exception Unsupported of string   (* the test uses a feature not supported by tinysol *)

(* address of the test contract in Forge *)
let test_addr = "0x7fa9385be102ac3eac297483dd6233d62b3e1496"

(* Forge funds the test contract with type(uint96).max wei *)
let test_balance = Z.pred (Z.shift_left Z.one 96)

(* maximum number of small steps per statement of the test contract. This is a limit
   of the test runner, not of the semantics: when it is exceeded the outcome of the
   statement is unknown, and the test is reported as failed (inconclusive) *)
let max_steps = 100_000
let step_limit_msg = "step limit reached (inconclusive: the execution might not terminate)"

type prank =
  | NoPrank
  | PrankOnce of addr        (* vm.prank: applies to the next call *)
  | PrankPersistent of addr  (* vm.startPrank: applies until vm.stopPrank *)

(* state of the execution of a test *)
type tstate = {
  st : sysstate;
  vars : env list;        (* locals of the current test function :: ... :: test contract variables *)
  prank : prank;
  expect_revert : bool;   (* vm.expectRevert is pending *)
  nonce : int;            (* used to generate the addresses of deployed contracts *)
}

type ctx = {
  contracts : (ide * string) list;   (* name -> source of the contracts that can be deployed with new *)
  funs : (ide * (local_var_decl list * test_stmt list)) list;  (* functions of the test contract *)
}


(******************************************************************************)
(*                              Expressions                                   *)
(******************************************************************************)

(* makeAddr(s): Forge uses keccak256(s); we just use the hex encoding of s *)
let make_addr (s : string) : addr =
  "0x" ^ String.concat "" (List.map (fun c -> Printf.sprintf "%02x" (Char.code c)) (List.of_seq (String.to_seq s)))

let fresh_addr (n : int) : addr = Printf.sprintf "0xc0de%04x" n

let children = function
  | MapR(a,b) | And(a,b) | Or(a,b) | Add(a,b) | Sub(a,b) | Mul(a,b) | Div(a,b)
  | Eq(a,b) | Neq(a,b) | Leq(a,b) | Lt(a,b) | Geq(a,b) | Gt(a,b) -> [a;b]
  | IfE(a,b,c) -> [a;b;c]
  | BalanceOf a | Not a | IntCast a | UintCast a | AddrCast a | PayableCast a
  | UnknownCast(_,a) | EnumCast(_,a) | ContractCast(_,a) -> [a]
  | FunCall(a,_,v,args) | LowCall(a,v,_,args) -> a :: v :: args
  | _ -> []

(* number of external calls performed by the evaluation of e *)
let rec count_calls e =
  (match e with FunCall _ | LowCall _ -> 1 | _ -> 0) + List.fold_left (fun n c -> n + count_calls c) 0 (children e)

let count_calls_list el = List.fold_left (fun n e -> n + count_calls e) 0 el

(* resolves test-level constructs in an expression of the test contract *)
let rec prep ctx e =
  let p = prep ctx in
  match e with
  | This -> AddrConst test_addr
  | UnknownCast("makeAddr", AddrConst s) -> AddrConst (make_addr s)
  | UnknownCast(c, a) when List.mem_assoc c ctx.contracts -> ContractCast(c, p a)
  | UnknownCast(f, _) -> raise (Unsupported ("call or cast " ^ f ^ "(...) within an expression"))
  | MapR(a,b) -> MapR(p a, p b)
  | BalanceOf a -> BalanceOf (p a)
  | Not a -> Not (p a)
  | And(a,b) -> And(p a, p b)
  | Or(a,b) -> Or(p a, p b)
  | Add(a,b) -> Add(p a, p b)
  | Sub(a,b) -> Sub(p a, p b)
  | Mul(a,b) -> Mul(p a, p b)
  | Div(a,b) -> Div(p a, p b)
  | Eq(a,b) -> Eq(p a, p b)
  | Neq(a,b) -> Neq(p a, p b)
  | Leq(a,b) -> Leq(p a, p b)
  | Lt(a,b) -> Lt(p a, p b)
  | Geq(a,b) -> Geq(p a, p b)
  | Gt(a,b) -> Gt(p a, p b)
  | IfE(a,b,c) -> IfE(p a, p b, p c)
  | IntCast a -> IntCast (p a)
  | UintCast a -> UintCast (p a)
  | AddrCast a -> AddrCast (p a)
  | PayableCast a -> PayableCast (p a)
  | EnumCast(x,a) -> EnumCast(x, p a)
  | ContractCast(x,a) -> ContractCast(x, p a)
  | FunCall(a,f,v,args) -> FunCall(p a, f, p v, List.map p args)
  | LowCall(a,v,sg,args) -> LowCall(p a, p v, sg, List.map p args)
  | BoolConst _ | IntConst _ | IntVal _ | UintVal _ | AddrConst _
  | BlockNum | Var _ | EnumOpt _ | ExecFunCall _ | ExecLowCall _ | TupleVal _ -> e

let int_of_val = function
  | Int n | Uint n -> n
  | v -> failwith ("integer expected, found " ^ string_of_exprval v)

let msg_of_exn = function
  | Failure m -> m
  | ex -> Printexc.to_string ex


(******************************************************************************)
(*           Evaluating expressions and commands from the test contract       *)
(******************************************************************************)

let test_fun = Proc("__forge_test", [], Skip, Public, Payable, [])

let with_frame caller vars st =
  { st with callstack = [{ callee = caller; callee_fun = test_fun; locals = vars }] }

let drop_frame st = { st with callstack = [] }

(* evaluates e in a frame whose callee is caller. Exceptions are reverts, except Step_limit *)
let eval_in caller vars st e : exprval * sysstate =
  let rec loop n (e, st) =
    if is_val e then (e, st)
    else if n = 0 then raise Step_limit
    else loop (n-1) (step_expr (e, st))
  in
  let (v, st') = loop max_steps (fold_literals_expr e, with_frame caller vars st) in
  (exprval_of_expr v, drop_frame st')

let eval_list caller vars st el : exprval list * sysstate =
  List.fold_left
    (fun (acc, st) e -> let (v, st') = eval_in caller vars st e in (acc @ [v], st'))
    ([], st) el

(* executes command c in a frame whose callee is caller. Exceptions are reverts, except Step_limit *)
let exec_in caller vars st c : sysstate =
  let rec loop n es = match es with
    | St st' -> st'
    | Reverted m -> failwith m
    | Returned _ -> failwith "unexpected return"
    | CmdSt _ ->
      if n = 0 then raise Step_limit
      else loop (n-1) (step_cmd es)
  in
  drop_frame (loop max_steps (CmdSt(fold_literals_cmd c, with_frame caller vars st)))

let ensure_account a st = if exists_account st a then st else faucet a Z.zero st

(* the sender of the calls of a statement performing n calls, and the next prank state *)
let caller_of ts n = match ts.prank with
  | NoPrank -> (test_addr, NoPrank)
  | PrankPersistent a -> (a, ts.prank)
  | PrankOnce _ when n = 0 -> (test_addr, ts.prank)
  | PrankOnce a when n = 1 -> (a, NoPrank)
  | PrankOnce _ -> raise (Unsupported "vm.prank followed by a statement performing more than one call")

(*
  runs k (the execution of a statement performing n calls), dealing with
  pranks and expected reverts. Returns None if the statement reverted as expected.
*)
let guarded ts n (k : addr -> sysstate -> 'a * sysstate) : 'a option * tstate =
  let caller, prank = caller_of ts n in
  let expecting = ts.expect_revert && n > 0 in
  if expecting && n > 1 then
    raise (Unsupported "vm.expectRevert followed by a statement performing more than one call");
  let ts = { ts with prank; expect_revert = ts.expect_revert && n = 0 } in
  match k caller ts.st with
  | (v, st') ->
    if expecting then raise (Test_failure "call did not revert as expected")
    else (Some v, { ts with st = st' })
  | exception ((Unsupported _ | Step_limit) as ex) -> raise ex
  | exception ex ->
    if expecting then (None, ts)
    else raise (Test_failure ("revert: " ^ msg_of_exn ex))


(******************************************************************************)
(*                         Variables of the test contract                     *)
(******************************************************************************)

let default_of (t : var_type) : exprval = match t with
  | VarT(UnknownBT _) -> Addr "0x0"   (* contract types *)
  | VarT bt -> default_var_value bt
  | MapT _ -> raise (Unsupported "mappings in test contracts")

let declare ts x v = match ts.vars with
  | e :: el -> { ts with vars = bind x v e :: el }
  | [] -> assert false

let coerce old v = match old, v with
  | Uint _, Int n when Z.sign n >= 0 -> Uint n
  | Int _, Uint n -> Int n
  | _ -> v

let assign ts x v = match lookup_locals x ts.vars with
  | None -> raise (Unsupported ("undeclared variable " ^ x))
  | Some old -> { ts with vars = update_locals ts.vars x (coerce old v) }

let split_last l = match List.rev l with
  | x :: rl -> (List.rev rl, x)
  | [] -> assert false


(******************************************************************************)
(*                                 Assertions                                 *)
(******************************************************************************)

let check_assert f vl =
  let fail m = raise (Test_failure m) in
  let s = string_of_exprval in
  let num = function Int n | Uint n -> Some n | _ -> None in
  let eq a b = match num a, num b with Some x, Some y -> Z.equal x y | _ -> a = b in
  let prefix rest = match rest with [Addr m] -> m ^ ": " | _ -> "" in
  let cmp op neg a b rest = match num a, num b with
    | Some x, Some y ->
      if not (op x y) then fail (prefix rest ^ "assertion failed: " ^ s a ^ " " ^ neg ^ " " ^ s b)
    | _ -> raise (Unsupported (f ^ " on non-integer values"))
  in
  match f, vl with
  | "assertEq", a :: b :: rest ->
    if not (eq a b) then fail (prefix rest ^ "assertion failed: " ^ s a ^ " != " ^ s b)
  | "assertNotEq", a :: b :: rest ->
    if eq a b then fail (prefix rest ^ "assertion failed: " ^ s a ^ " == " ^ s b)
  | ("assertTrue" | "assert"), Bool b :: rest -> if not b then fail (prefix rest ^ "assertion failed")
  | "assertFalse", Bool b :: rest -> if b then fail (prefix rest ^ "assertion failed")
  | "assertGt", a :: b :: rest -> cmp Z.gt  "<=" a b rest
  | "assertGe", a :: b :: rest -> cmp Z.geq "<"  a b rest
  | "assertLt", a :: b :: rest -> cmp Z.lt  ">=" a b rest
  | "assertLe", a :: b :: rest -> cmp Z.leq ">"  a b rest
  | _ -> raise (Unsupported (f ^ " with these arguments"))

let is_assert f = List.mem f
  ["assertEq"; "assertNotEq"; "assertTrue"; "assertFalse"; "assertGt"; "assertGe"; "assertLt"; "assertLe"; "assert"]


(******************************************************************************)
(*                                 Statements                                 *)
(******************************************************************************)

let rec exec_stmt ctx ts (s : test_stmt) : tstate = match s with

  | TCall(Var "vm", f, _, args) -> cheatcode ctx ts f args

  | TCall(e, f, v, args) ->
    let e, v, args = prep ctx e, prep ctx v, List.map (prep ctx) args in
    let n = 1 + count_calls_list (e :: v :: args) in
    snd (guarded ts n (fun caller st -> ((), exec_in caller ts.vars st (ProcCall(e, f, v, args)))))

  | TTransfer(rcv, amt) ->
    let rcv, amt = prep ctx rcv, prep ctx amt in
    let n = 1 + count_calls_list [rcv; amt] in
    snd (guarded ts n (fun caller st -> ((), exec_in caller ts.vars st (Send(rcv, amt)))))

  | TAssign(x, r) -> (match eval_rhs ctx ts r with
    | (Some v, ts) -> assign ts x v
    | (None, ts) -> ts)

  | TDecl(vd, r) ->
    let ts = declare ts vd.name (default_of vd.ty) in
    (match r with None -> ts | Some r -> exec_stmt ctx ts (TAssign(vd.name, r)))

  | TDiscard r -> snd (eval_rhs ctx ts r)

  | TInternal(f, args) when is_assert f ->
    let args = List.map (prep ctx) args in
    (match guarded ts (count_calls_list args) (fun caller st -> eval_list caller ts.vars st args) with
    | (Some vl, ts) -> check_assert f vl; ts
    | (None, ts) -> ts)

  | TInternal("deal", args) -> cheatcode ctx ts "deal" args
  | TInternal("hoax", [a; n]) -> cheatcode ctx (cheatcode ctx ts "deal" [a; n]) "prank" [a]
  | TInternal("startHoax", [a; n]) -> cheatcode ctx (cheatcode ctx ts "deal" [a; n]) "startPrank" [a]

  | TInternal(f, args) -> (match List.assoc_opt f ctx.funs with
    | Some (formals, body) when List.length formals = List.length args ->
      let args = List.map (prep ctx) args in
      (match guarded ts (count_calls_list args) (fun caller st -> eval_list caller ts.vars st args) with
      | (None, ts) -> ts
      | (Some vl, ts) ->
        (* the helper sees its parameters and the test contract variables *)
        let (locals, state) = split_last ts.vars in
        let params = List.fold_left2 (fun env (vd : local_var_decl) v -> bind vd.name (coerce (default_of vd.ty) v) env) botenv formals vl in
        let ts' = run_body ctx { ts with vars = [params; state] } body in
        { ts' with vars = locals @ [snd (split_last ts'.vars)] })
    | _ -> raise (Unsupported ("function " ^ f ^ "/" ^ string_of_int (List.length args))))

(* evaluates the right-hand side of an assignment *)
and eval_rhs ctx ts (r : test_rhs) : exprval option * tstate = match r with
  | RExpr e ->
    let e = prep ctx e in
    guarded ts (count_calls e) (fun caller st -> eval_in caller ts.vars st e)
  | RNew(c, v, args) ->
    let src = match List.assoc_opt c ctx.contracts with
      | Some src -> src
      | None -> raise (Unsupported ("contract " ^ c ^ " not found (missing import?)")) in
    let v, args = prep ctx v, List.map (prep ctx) args in
    let a = fresh_addr ts.nonce in
    let ts = { ts with nonce = ts.nonce + 1 } in
    guarded ts (1 + count_calls_list (v :: args)) (fun caller st ->
      let (value, st) = eval_in caller ts.vars st v in
      let (argv, st) = eval_list caller ts.vars st args in
      let tx = { txsender = caller; txto = a; txfun = "constructor"; txargs = Addr src :: argv; txvalue = int_of_val value } in
      match exec_tx_with (exec_cmd_bounded max_steps) tx st with
      | Ok st' -> (Addr a, st')
      | Error m -> failwith m)

and cheatcode ctx ts f args =
  let args = List.map (prep ctx) args in
  if count_calls_list args > 0 then raise (Unsupported ("calls in the arguments of vm." ^ f));
  match f, fst (eval_list test_addr ts.vars ts.st args) with
  | "deal", [Addr a; n] ->
    let st = ensure_account a ts.st in
    { ts with st = { st with accounts = bind a { (st.accounts a) with balance = int_of_val n } st.accounts } }
  | "prank", [Addr a] -> { ts with prank = PrankOnce a; st = ensure_account a ts.st }
  | "startPrank", [Addr a] -> { ts with prank = PrankPersistent a; st = ensure_account a ts.st }
  | "stopPrank", [] -> { ts with prank = NoPrank }
  | "expectRevert", [] -> { ts with expect_revert = true }
  | "roll", [n] -> { ts with st = { ts.st with blocknum = Z.to_int (int_of_val n) } }
  | "label", _ -> ts
  | _ -> raise (Unsupported ("cheatcode vm." ^ f ^ " with these arguments"))

(* executes a function body in a new scope for local variables *)
and run_body ctx ts body =
  let ts' = List.fold_left (exec_stmt ctx) { ts with vars = botenv :: ts.vars } body in
  { ts' with vars = List.tl ts'.vars }


(******************************************************************************)
(*                                 Running tests                              *)
(******************************************************************************)

let run_test ctx members (body : test_stmt list) : (unit, string) result =
  try
    (* as in Forge, tests start at block number 1 *)
    let st = { (faucet test_addr test_balance init_sysstate) with blocknum = 1 } in
    let ts = { st; vars = [botenv]; prank = NoPrank; expect_revert = false; nonce = 1 } in
    (* deployment of the test contract: state variables, in declaration order *)
    let ts = List.fold_left (fun ts m -> match m with
      | TVar(t, x, r) ->
        let ts = declare ts x (default_of t) in
        (match r with None -> ts | Some r -> exec_stmt ctx ts (TAssign(x, r)))
      | TFun _ -> ts) ts members in
    let ts = match List.assoc_opt "setUp" ctx.funs with
      | Some (_, b) -> run_body ctx ts b
      | None -> ts in
    let ts = run_body ctx ts body in
    if ts.expect_revert then Error "vm.expectRevert was not followed by a call" else Ok ()
  with
  | Test_failure m -> Error m
  | Unsupported m -> Error ("unsupported by tinysol: " ^ m)
  | Step_limit -> Error step_limit_msg
  | ex -> Error (msg_of_exn ex)


(******************************************************************************)
(*                                Loading test files                          *)
(******************************************************************************)

let starts_with p s = String.length s >= String.length p && String.sub s 0 (String.length p) = p

(* paths of the import directives in src *)
let scan_imports (src : string) : string list =
  let len = String.length src in
  let is_ident_char = function 'a'..'z' | 'A'..'Z' | '0'..'9' | '_' -> true | _ -> false in
  let rec scan i acc =
    if i + 6 > len then List.rev acc
    else if String.sub src i 6 = "import"
         && (i = 0 || not (is_ident_char src.[i-1]))
         && (i + 6 = len || not (is_ident_char src.[i+6])) then
      match String.index_from_opt src i ';' with
      | None -> List.rev acc
      | Some semi ->
        let directive = String.sub src i (semi - i) in
        (match String.index_opt directive '"' with
         | Some q1 ->
           (match String.index_from_opt directive (q1+1) '"' with
            | Some q2 -> scan (semi + 1) (String.sub directive (q1+1) (q2-q1-1) :: acc)
            | None -> scan (semi + 1) acc)
         | None -> scan (semi + 1) acc)
    else scan (i + 1) acc
  in scan 0 []

(* relative imports are resolved w.r.t. the importing file, the others w.r.t. the project root *)
let resolve_import (base : string) (p : string) : string option =
  if starts_with "forge-std/" p then None
  else
    let f = if starts_with "./" p || starts_with "../" p then Filename.concat (Filename.dirname base) p else p in
    if Sys.file_exists f then Some f
    else raise (Unsupported ("cannot resolve import \"" ^ p ^ "\" in " ^ base))

(* contracts defined in file (excluding test contracts) and in the files it imports, transitively *)
let rec load_contracts (visited : string list) (file : string) : string list * (ide * string) list =
  if List.mem file visited then (visited, [])
  else
    let visited = file :: visited in
    let imports = List.filter_map (resolve_import file) (scan_imports (read_file file)) in
    let (visited, imported) = List.fold_left
      (fun (vis, acc) f -> let (vis, cs) = load_contracts vis f in (vis, acc @ cs))
      (visited, []) imports in
    let own = List.map (fun c -> (c, read_contract_in_file c file)) (contract_names_in_file file) in
    (visited, imported @ own)

(* a test contract is a contract that inherits (from Test) *)
let is_test_contract (src : string) : bool =
  let lb = Lexing.from_string src in
  try (match Lexer.read_token lb, Lexer.read_token lb, Lexer.read_token lb with
    | Parser.CONTRACT, Parser.ID _, Parser.IS -> true
    | _ -> false)
  with _ -> false

let parse_test_contract (src : string) : test_contract =
  let lb = Lexing.from_string src in
  try Parser.test_contract Lexer.read_token lb
  with _ ->
    let pos = lb.Lexing.lex_curr_p.Lexing.pos_cnum in
    let from = max 0 (pos - 40) in
    let near = String.sub src from (min (String.length src - from) 60) in
    failwith ("syntax error in test contract (not in the subset supported by tinysol) near: ..." ^ near ^ "...")

(* runs all the test contracts in file. Returns true iff all tests pass *)
let rec run_file (file : string) : bool =
  try run_file_exn file
  with ex ->
    Printf.printf "Error in %s: %s\n\n" file (match ex with Unsupported m -> "unsupported by tinysol: " ^ m | _ -> msg_of_exn ex);
    false

and run_file_exn (file : string) : bool =
  let (_, all) = load_contracts [] file in
  let tests, deployable = List.partition (fun (_, src) -> is_test_contract src) all in
  let own = contract_names_in_file file in
  let tests = List.filter (fun (c, _) -> List.mem c own) tests in
  List.fold_left (fun ok (cname, src) ->
    let (TestContract(_, members)) = parse_test_contract src in
    let funs = List.filter_map (function TFun(f, al, b) -> Some (f, (al, b)) | TVar _ -> None) members in
    let ctx = { contracts = deployable; funs } in
    let test_funs = List.sort compare (List.filter (fun (f, _) -> starts_with "test" f) funs) in
    Printf.printf "Ran %d tests for %s:%s\n" (List.length test_funs) file cname;
    let results = List.map (fun (f, (al, body)) ->
      let res = if al <> [] then Error "unsupported by tinysol: fuzz tests" else run_test ctx members body in
      (match res with
       | Ok () -> Printf.printf "[PASS] %s()\n" f
       | Error m -> Printf.printf "[FAIL: %s] %s()\n" m f);
      res) test_funs in
    let failed = List.length (List.filter Result.is_error results) in
    Printf.printf "Suite result: %s. %d passed; %d failed\n\n"
      (if failed = 0 then "ok" else "FAILED") (List.length results - failed) failed;
    ok && failed = 0) true tests
