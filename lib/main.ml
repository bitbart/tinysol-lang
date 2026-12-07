open Ast
open Sysstate
open Utils


(******************************************************************************)
(*                      Small-step semantics of expressions                   *)
(******************************************************************************)

exception TypeError of string
exception NoRuleApplies

let () = Printexc.register_printer (function
  | NonIntegerLiteral e -> Some ("non-integer literal " ^ Prettyprint.string_of_expr e)
  | LiteralDivByZero e -> Some ("division by zero in literal " ^ Prettyprint.string_of_expr e)
  | _ -> None)

(******************************************************************************)
(*                 Function dispatch (low-level calls, fallback)              *)
(******************************************************************************)

(* ABI type of a base type, as used in function signatures *)
let abi_type = function
  | IntBT -> "int256"
  | UintBT -> "uint256"
  | BoolBT -> "bool"
  | AddrBT _ | ContractBT _ -> "address"
  | EnumBT _ -> "uint8"
  | UnknownBT _ -> assert(false) (* should not happen after preprocessing *)

let is_special_fun f = List.mem f ["constructor"; "receive"; "fallback"]

(* signature of a function that can be called from other contracts *)
let signature_of_fun = function
  | Proc(f,al,_,v,_,_) when (v = Public || v = External) && not (is_special_fun f) ->
    Some (f ^ "(" ^ String.concat "," (List.map (fun (vd : local_var_decl) -> match vd.ty with
      | VarT t -> abi_type t
      | MapT _ -> "mapping") al) ^ ")")
  | _ -> None

let get_mutability_of_fun = function
  | Constr(_,_,m) -> m
  | Proc(_,_,_,_,m,_) -> m

(* the function executed when a contract receives a message:
   - with empty calldata (sg = None): receive(), if any, otherwise fallback();
   - with calldata abi.encodeWithSignature(s, ...): the public/external function
     with signature s (matched literally, as the function selector is the hash
     of s), if any, otherwise fallback().
   The boolean is true iff the function is receive() or fallback(), which do
   not take the arguments of the message. *)
let dispatch (Contract(_,_,_,fdl) as c) (sg : string option) : (fun_decl * bool) option =
  let special f = Option.map (fun fd -> (fd, true)) (find_fun_in_contract c f) in
  match sg with
  | None -> (match special "receive" with Some r -> Some r | None -> special "fallback")
  | Some s -> (match List.find_opt (fun fd -> signature_of_fun fd = Some s) fdl with
    | Some fd -> Some (fd, false)
    | None -> special "fallback")

let is_low_call = function LowCall _ | ExecLowCall _ -> true | _ -> false

let default_var_value = function 
| IntBT       -> Int Z.zero
| UintBT      -> Uint Z.zero
| BoolBT      -> Bool false
| AddrBT _    -> Addr "0x0"
| UnknownBT _ -> assert(false) (* should not happen after contract preprocessing *)
| EnumBT _    -> Uint Z.zero
| ContractBT _-> Addr "0x0"

(* checked arithmetic. As in Solidity (>= 0.8), an operation reverts when its
   result does not fit in its type (uint256 or int256). Operations between
   literals are exact (literal expressions are folded before execution) *)
(* A high-level call reverts when the callee returns fewer values than it
   declares: this happens when the callee executes selfdestruct, which ends the
   frame with no returned data. As in Solidity, this also applies to calls whose
   results are discarded (ProcCall). The frame of the callee is on top of st *)
let returned_too_few (vl : exprval list) (st : sysstate) : bool =
  match (List.hd st.callstack).callee_fun with
  | Proc(_,_,_,_,_,ret) -> List.length vl < List.length ret
  | Constr _ -> false

let returned_too_few_msg = "the callee returned fewer values than declared (selfdestruct)"

let overflow () = failwith "arithmetic overflow"
let check_uint r =
  if Z.sign r < 0 then failwith "arithmetic underflow (negative uint)"
  else if Z.gt r Word.uint_max then overflow ()
  else r
let check_int r = if Word.fits_int r then r else overflow ()

(* applies an arithmetic operation to two values. A literal operand takes the
   type of the other operand (the typechecker ensures that it fits) *)
let arith (name : string) (op : Z.t -> Z.t -> Z.t) (e1 : expr) (e2 : expr) : expr =
  match e1,e2 with
  | (IntConst n1, IntConst n2) -> IntConst (op n1 n2)
  | (IntConst n1, UintVal n2) when Z.sign n1 >= 0 -> UintVal (check_uint (op n1 n2))
  | (UintVal n1, IntConst n2) when Z.sign n2 >= 0 -> UintVal (check_uint (op n1 n2))
  | (UintVal n1, UintVal n2) -> UintVal (check_uint (op n1 n2))
  | (IntConst n1, IntVal n2)
  | (IntVal n1, IntConst n2)
  | (IntVal n1, IntVal n2) -> IntVal (check_int (op n1 n2))
  | _ -> raise (TypeError (name ^ ": type mismatch between the operands"))

(* compares two integer values *)
let compare_int (name : string) (e1 : expr) (e2 : expr) : int = match e1,e2 with
  | (IntConst n1,IntConst n2)
  | (IntConst n1,IntVal n2)
  | (IntVal n1,IntConst n2)
  | (UintVal n1,UintVal n2)
  | (IntVal n1,IntVal n2) -> Z.compare n1 n2
  | (UintVal n1,IntConst n2) when Z.sign n2 >= 0 -> Z.compare n1 n2
  | (IntConst n1,UintVal n2) when Z.sign n1 >= 0 -> Z.compare n1 n2
  | _ -> raise (TypeError name)

(* equality between two values *)
let equal_val (name : string) (e1 : expr) (e2 : expr) : bool = match e1,e2 with
  | (AddrConst a1,AddrConst a2) -> a1 = a2
  | (BoolConst b1,BoolConst b2) -> b1 = b2
  | _ -> compare_int name e1 e2 = 0

let rec step_expr (e,st) = match e with
  | e when is_val e -> raise NoRuleApplies

  | This -> ((AddrConst (List.hd(st.callstack)).callee), st)

  | BlockNum -> 
    if get_mutability st == Pure then
      failwith "Cannot read block.num in pure function"
    else 
      (UintVal (Z.of_int st.blocknum), st)

  | Var x ->   
    if lookup_locals x (List.hd st.callstack).locals == None && get_mutability st == Pure then
      failwith ("Cannot read state variable " ^ x ^ " in pure function")
    else 
      (expr_of_exprval (Option.get (lookup_var x st)), st)

  | MapR(Var x,e2) when is_val e2 ->
    if get_mutability st == Pure then
      failwith "Cannot read maps in pure function"
    else 
      (match Option.get (lookup_var x st) with
      | Map m -> (expr_of_exprval (m (exprval_of_expr e2)), st)
      | _ -> failwith "step_expr: wrong type checking of map?")

  | MapR(Var x,e2) ->
    let (e2', st') = step_expr (e2, st) in (MapR(Var x,e2'), st')
  | MapR(e1,e2) ->
    let (e1', st') = step_expr (e1, st) in (MapR(e1',e2), st')

  | BalanceOf e when is_val e ->
    if get_mutability st == Pure then
      failwith "Cannot read state variables in pure function"
    else 
      let b = addr_of_expr e in (UintVal (lookup_balance b st), st)
    | BalanceOf e -> 
      let (e', st') = step_expr (e, st) in (BalanceOf e', st')

  | Not(e) when is_val e -> 
    let b = bool_of_expr e in (BoolConst (not b), st)
  | Not(e) -> 
    let (e', st') = step_expr (e, st) in (Not e', st')

  | And(e1,_) when is_val e1 && bool_of_expr e1 == false->
     (BoolConst false, st)
  | And(e1,e2) when is_val e1 && is_val e2 ->
    let (b1,b2) = bool_of_expr e1,bool_of_expr e2 in 
    (BoolConst (b1 && b2), st)         
  | And(e1,e2) when is_val e1 ->
    let (e2', st') = step_expr (e2, st) in (And(e1,e2'), st')
  | And(e1,e2) -> 
    let (e1', st') = step_expr (e1, st) in (And(e1',e2), st')
    
  | Or(e1,_) when is_val e1 && bool_of_expr e1 == true->
     (BoolConst true, st)
  | Or(e1,e2) when is_val e1 && is_val e2 ->
    let (b1,b2) = bool_of_expr e1,bool_of_expr e2 in 
    (BoolConst(b1 || b2), st)
  | Or(e1,e2) when is_val e1 ->
    let (e2', st') = step_expr (e2, st) in (Or(e1,e2'), st')
  | Or(e1,e2) -> 
    let (e1', st') = step_expr (e1, st) in (Or(e1',e2), st')

  | Add(e1,e2) when is_val e1 && is_val e2 -> (arith "Add" Z.add e1 e2, st)
  | Add(e1,e2) when is_val e1 ->
    let (e2', st') = step_expr (e2, st) in (Add(e1,e2'), st')
  | Add(e1,e2) -> 
    let (e1', st') = step_expr (e1, st) in (Add(e1',e2), st')

  | Sub(e1,e2) when is_val e1 && is_val e2 -> (arith "Sub" Z.sub e1 e2, st)
  | Sub(e1,e2) when is_val e1 ->
    let (e2', st') = step_expr (e2, st) in (Sub(e1,e2'), st')
  | Sub(e1,e2) -> 
    let (e1', st') = step_expr (e1, st) in (Sub(e1',e2), st')

  | Mul(e1,e2) when is_val e1 && is_val e2 -> (arith "Mul" Z.mul e1 e2, st)
  | Mul(e1,e2) when is_val e1 ->
    let (e2', st') = step_expr (e2, st) in (Mul(e1,e2'), st')
  | Mul(e1,e2) -> 
    let (e1', st') = step_expr (e1, st) in (Mul(e1',e2), st')

  (* integer division, rounding towards zero (as Z.div). Division by zero reverts.
     Literal subexpressions such as (1/3)*6 are evaluated exactly by
     fold_literals_expr before execution, so here operands are runtime values *)
  | Div(e1,e2) when is_val e1 && is_val e2 ->
    if Z.equal (int_of_expr e2) Z.zero then failwith "Division by zero"
    else (arith "Div" Z.div e1 e2, st)
  | Div(e1,e2) when is_val e1 ->
    let (e2', st') = step_expr (e2, st) in (Div(e1,e2'), st')
  | Div(e1,e2) -> 
    let (e1', st') = step_expr (e1, st) in (Div(e1',e2), st')

  | Eq(e1,e2) when is_val e1 && is_val e2 -> (BoolConst (equal_val "Eq" e1 e2), st)
  | Eq(e1,e2) when is_val e1 ->
    let (e2', st') = step_expr (e2, st) in (Eq(e1,e2'), st')
  | Eq(e1,e2) -> 
    let (e1', st') = step_expr (e1, st) in (Eq(e1',e2), st')

  | Neq(e1,e2) when is_val e1 && is_val e2 -> (BoolConst (not (equal_val "Neq" e1 e2)), st)
  | Neq(e1,e2) when is_val e1 ->
    let (e2', st') = step_expr (e2, st) in (Neq(e1,e2'), st')
  | Neq(e1,e2) -> 
    let (e1', st') = step_expr (e1, st) in (Neq(e1',e2), st')

  | Leq(e1,e2) when is_val e1 && is_val e2 -> (BoolConst (compare_int "Leq" e1 e2 <= 0), st)
  | Leq(e1,e2) when is_val e1 ->
    let (e2', st') = step_expr (e2, st) in (Leq(e1,e2'), st')
  | Leq(e1,e2) -> 
    let (e1', st') = step_expr (e1, st) in (Leq(e1',e2), st')

  | Lt(e1,e2) when is_val e1 && is_val e2 -> (BoolConst (compare_int "Lt" e1 e2 < 0), st)
  | Lt(e1,e2) when is_val e1 ->
    let (e2', st') = step_expr (e2, st) in (Lt(e1,e2'), st')
  | Lt(e1,e2) -> 
    let (e1', st') = step_expr (e1, st) in (Lt(e1',e2), st')

  | Geq(e1,e2) when is_val e1 && is_val e2 -> (BoolConst (compare_int "Geq" e1 e2 >= 0), st)
  | Geq(e1,e2) when is_val e1 ->
    let (e2', st') = step_expr (e2, st) in (Geq(e1,e2'), st')
  | Geq(e1,e2) -> 
    let (e1', st') = step_expr (e1, st) in (Geq(e1',e2), st')

  | Gt(e1,e2) when is_val e1 && is_val e2 -> (BoolConst (compare_int "Gt" e1 e2 > 0), st)
  | Gt(e1,e2) when is_val e1 ->
    let (e2', st') = step_expr (e2, st) in (Gt(e1,e2'), st')
  | Gt(e1,e2) -> 
    let (e1', st') = step_expr (e1, st) in (Gt(e1',e2), st')

  | IfE(e1,e2,e3) when is_val e1 -> 
    let b1 = bool_of_expr e1 in ((if b1 then e2 else e3), st)
  | IfE(e1,e2,e3) -> 
    let (e1', st') = step_expr (e1, st) in (IfE(e1',e2,e3), st')    

  (* conversions between int and uint reinterpret the two's complement
     representation, as in Solidity: they never revert *)
  | IntCast(e) when is_val e -> (match e with
    | IntConst n -> (IntConst n, st)
    | IntVal n   -> (IntVal n, st)
    | UintVal n  -> (IntVal (Word.int_of_uint n), st)
    | _ -> raise (TypeError "Cast of a non-integer expression"))
  | IntCast(e) -> 
    let (e', st') = step_expr (e, st) in (IntCast(e'), st')    

  | UintCast(e) when is_val e -> (match e with
    | IntConst n when Z.sign n >= 0 -> (IntConst n, st)
    | IntVal n             -> (UintVal (Word.uint_of_int n), st)
    | UintVal n            -> (UintVal n, st)
    (* the typechecker rejects the conversion of a negative literal *)
    | IntConst _ -> raise (TypeError "conversion of a negative literal to uint")
    | _ -> raise (TypeError "Cast of a non-uint expression"))
  | UintCast(e) -> 
    let (e', st') = step_expr (e, st) in (UintCast(e'), st')    

  | AddrCast(e) when is_val e -> 
      let b = addr_of_expr e in (AddrConst b, st)
  | AddrCast(e) -> 
    let (e', st') = step_expr (e, st) in (AddrCast(e'), st')    

  | PayableCast(e) when is_val e -> 
      let b = addr_of_expr e in (AddrConst b, st) (* payable cast is only implemented by the type checker *)
  | PayableCast(e) -> 
    let (e', st') = step_expr (e, st) in (PayableCast(e'), st')    

  | EnumOpt(x,o) -> (match lookup_enum_option st x o with
    | Some n -> (IntConst (Z.of_int n), st)
    | None -> failwith "Enum lookup failed (bug in typechecking?)")

  | EnumCast(x,e) when is_val e -> (match exprval_of_expr e with
      | Int n 
      | Uint n -> (match (if Z.fits_int n then reverse_lookup_enum_option st x (Z.to_int n) else None) with
        | Some _ -> (IntConst n, st)
        | None -> raise (TypeError "EnumCast"))
      | _ -> raise (TypeError "EnumCast: expression is not an Int")
      )
  | EnumCast(x,e) -> 
    let (e', st') = step_expr (e, st) in (EnumCast(x,e'), st')    

  | ContractCast(_,e) when is_val e -> (match exprval_of_expr e with
      | Addr a -> (AddrConst a, st)   
      | _ -> raise (TypeError "ContractCast: expression is not an Addr")
      )
  | ContractCast(x,e) -> 
    let (e', st') = step_expr (e, st) in (ContractCast(x,e'), st')    

  | FunCall(e_to,f,e_value,e_args) when is_val e_to && is_val e_value && List.for_all is_val e_args ->  
    (* retrieve function declaration *)
    let txfrom = addr_of_exprval (Addr (List.hd(st.callstack)).callee) in 
    let txto = addr_of_expr e_to in
    let txvalue  = int_of_expr e_value in
    let () = check_value_transfer st txto txvalue in
    let txargs = List.map (fun arg -> exprval_of_expr arg) e_args in
    if Z.lt (lookup_balance txfrom st) txvalue then 
      failwith ("sender has not sufficient wei balance")
    else
    let from_state = 
      { (st.accounts txfrom) with balance = Z.sub (st.accounts txfrom).balance txvalue } in
    let to_state  = 
      { (st.accounts txto) with balance = Z.add (st.accounts txto).balance txvalue } in 
    (* a call that expects a return value cannot be served by fallback() *)
    let fdecl = match find_fun_in_sysstate st txto f with
      | Some fd -> fd
      | None -> failwith ("function " ^ f ^ " not found at address " ^ txto) in
    if Z.sign txvalue > 0 && get_mutability_of_fun fdecl <> Payable then 
      failwith "sending ETH to a non-payable function" else
    (* setup new callstack frame *)
    let xl = get_var_decls_from_fun fdecl in
    let xl',vl' =
      { ty=VarT(AddrBT false); name="msg.sender"; } :: 
      { ty=VarT(UintBT); name="msg.value"; } :: xl,
      Addr txfrom :: 
      Uint txvalue :: txargs
    in
    let fr' = { callee = txto; callee_fun = fdecl; locals = [bind_fargs_aargs xl' vl'] } in 
    let st' = { accounts = st.accounts 
                  |> bind txfrom from_state
                  |> bind txto to_state; 
                callstack = fr' :: st.callstack;
                blocknum = st.blocknum;
                active = st.active;
                stipend = st.stipend;
                checkpoints = st.checkpoints } in
    (* as in Solidity, a function that terminates without return
       returns the default values of its return types *)
    let c = match fdecl with
      | Proc(_,_,c,_,_,(_ :: _ as ret)) ->
          Seq(c, Return (List.map (fun t -> expr_of_exprval (default_var_value t)) ret))
      | _ -> get_cmd_from_fun fdecl in
    (ExecFunCall(c), st')

  | FunCall(e_to,f,e_value,e_args) when is_val e_to && is_val e_value -> 
    let (e_args', st') = step_expr_list (e_args, st) in 
    (FunCall(e_to,f,e_value,e_args'), st')

  | FunCall(e_to,f,e_value,e_args) when is_val e_to -> 
    let (e_value', st') = step_expr (e_value, st) in 
    (FunCall(e_to,f,e_value',e_args), st')
  
  | FunCall(e_to,f,e_value,e_args) -> 
    let (e_to', st') = step_expr (e_to, st) in
    (FunCall(e_to',f,e_value,e_args), st')

  (* low-level call: a failure of the callee does not revert the caller,
     but rolls back the state to the one before the call, and returns false *)
  | LowCall(e_to,e_value,sg,e_args) when is_val e_to && is_val e_value && List.for_all is_val e_args ->
    let txfrom = (List.hd st.callstack).callee in
    let txto = addr_of_expr e_to in
    let txvalue = int_of_expr e_value in
    let txargs = List.map exprval_of_expr e_args in
    (* within a receive() called by transfer, sending ETH makes the caller run out of gas *)
    let () = check_value_transfer st txto txvalue in
    let fail = (BoolConst false, st) in
    if Z.lt (lookup_balance txfrom st) txvalue then fail else
    let from_state = { (st.accounts txfrom) with balance = Z.sub (st.accounts txfrom).balance txvalue } in
    let accounts = st.accounts |> bind txfrom from_state in
    let to_code = if exists_account st txto then (st.accounts txto).code else None in
    (match to_code with
    | None ->
      (* an account without code accepts any call *)
      let to_state = if exists_account st txto 
        then { (st.accounts txto) with balance = Z.add (st.accounts txto).balance txvalue }
        else { balance = txvalue; storage = botenv; code = None } in
      let active = if List.mem txto st.active then st.active else txto :: st.active in
      (BoolConst true, { st with accounts = accounts |> bind txto to_state; active })
    | Some c -> match dispatch c sg with
      | None -> fail
      | Some (fd, _) when Z.sign txvalue > 0 && get_mutability_of_fun fd <> Payable -> fail
      | Some (fd, special) ->
        let xl = get_var_decls_from_fun fd in
        let args = if special then [] else txargs in
        if List.length xl <> List.length args then fail else
        match (try Some (bind_fargs_aargs
                  ({ ty=VarT(AddrBT false); name="msg.sender"; } :: { ty=VarT(UintBT); name="msg.value"; } :: xl)
                  (Addr txfrom :: Uint txvalue :: args))
               with _ -> None) with
        | None -> fail
        | Some env ->
          let to_state = { (accounts txto) with balance = Z.add (accounts txto).balance txvalue } in
          let fr' = { callee = txto; callee_fun = fd; locals = [env] } in
          (ExecLowCall (get_cmd_from_fun fd),
           { st with accounts = accounts |> bind txto to_state;
                     callstack = fr' :: st.callstack;
                     checkpoints = st :: st.checkpoints }))

  | LowCall(e_to,e_value,sg,e_args) when is_val e_to && is_val e_value ->
    let (e_args', st') = step_expr_list (e_args, st) in
    (LowCall(e_to,e_value,sg,e_args'), st')
  | LowCall(e_to,e_value,sg,e_args) when is_val e_to ->
    let (e_value', st') = step_expr (e_value, st) in
    (LowCall(e_to,e_value',sg,e_args), st')
  | LowCall(e_to,e_value,sg,e_args) ->
    let (e_to', st') = step_expr (e_to, st) in
    (LowCall(e_to',e_value,sg,e_args), st')

  | ExecLowCall(c) ->
    let success s = let s' = pop_frame s in { s' with checkpoints = List.tl s'.checkpoints } in
    let rollback () = match st.checkpoints with
      | cp :: _ -> (BoolConst false, cp)
      | [] -> failwith "low-level call without checkpoint" in
    (match (try step_cmd (CmdSt(c,st)) with ex -> Reverted (Printexc.to_string ex)) with
    | St st1
    | Returned (_, st1) -> (BoolConst true, success st1)
    | Reverted _ -> rollback ()
    | CmdSt(c',st1) -> (ExecLowCall c', st1))

  | ExecFunCall(c) -> (match step_cmd (CmdSt(c,st)) with
    | St _ -> failwith "function terminated without return"
    | Reverted s -> failwith s
    | Returned (vl, st1) when returned_too_few vl st1 -> failwith returned_too_few_msg
    | Returned (vl, st1) -> (match vl with
      | [v] -> (expr_of_exprval v, pop_frame st1)
      (* zero or multiple return values: a tuple, which can only be deconstructed *)
      | _ -> (TupleVal (List.map expr_of_exprval vl), pop_frame st1)
    )
    | CmdSt(c',st') -> (ExecFunCall(c'),st')
    )

  | _ -> assert(false)

(* Perform a single evaluation step on a list of actual arguments *)
and step_expr_list (el, st) = match el with
  | [] -> (el, st)
  | e::tl when is_val e -> 
    let (el',st') = step_expr_list (tl, st) in (e::el', st')
  | e::tl -> 
    let (e',st') = step_expr (e, st) in (e'::tl, st')


(******************************************************************************)
(*                       Small-step semantics of commands                     *)
(******************************************************************************)

and step_cmd = function
    (* final states do not step *)
  | St _ | Reverted _ | Returned _ -> raise NoRuleApplies

  | CmdSt(c,st) -> (match c with

    | Skip -> St st
    | Placeholder -> assert(false) (* should not happen after modifier expansion *)

    | Assign(x,e) when is_val e ->
      (* x is a local variable *)
      if lookup_locals x (List.hd st.callstack).locals <> None then
          St (update_var st x (exprval_of_expr_typechecked e (type_of_var x st)))
      else (match find_var_decl_in_sysstate st x with
        | Some vd when vd.mutability = Constant 
          -> Reverted "Cannot assign to constant variable"
        | Some vd when vd.mutability = Immutable && not (in_constructor st) 
          -> Reverted "Assign to immutable variable only in constructor"
        | _ when leq_mutability (get_mutability st) View -> Reverted "Cannot assign state variables from pure function"
        | _ -> check_sstore st x; St (update_var st x (exprval_of_expr_typechecked e (type_of_var x st))))
        
    | Assign(x,e) -> 
      let (e', st') = step_expr (e, st) in CmdSt(Assign(x,e'), st')

    (* (x1, ..., xn) = e: e is first evaluated to a tuple (v1, ..., vn),
       then each xi (if present) is assigned vi, from left to right *)
    | Decons(xl,TupleVal vl) when List.for_all is_val vl ->
      if List.length xl <> List.length vl then failwith "deconstruction: wrong number of components" else
      let c = List.fold_right2 (fun x v acc -> match x with
        | Some x -> Seq(Assign(x,v), acc)
        | None -> acc) xl vl Skip in
      CmdSt(c, st)
    (* (x, ) = e, where e is a low-level call: the value is the success flag *)
    | Decons(xl,e) when is_val e -> (match xl with
      | Some x :: _ -> CmdSt(Assign(x,e), st)
      | _ -> St st)
    | Decons(xl,e) ->
      let (e', st') = step_expr (e, st) in CmdSt(Decons(xl,e'), st')

    | MapW(x,ek,ev) when is_val ek && is_val ev -> (
      match find_var_decl_in_sysstate st x with
        | Some vd when vd.mutability <> Mutable 
          -> Reverted "Mappings must be mutable"
        | _ when leq_mutability (get_mutability st) View -> Reverted "Cannot assign state variables from pure function"
        | _ -> check_sstore st x; St (update_map st x (exprval_of_expr ek) (exprval_of_expr ev)))

    | MapW(x,ek,ev) when is_val ek -> 
      let (ev', st') = step_expr (ev, st) in 
      CmdSt(MapW(x,ek,ev'), st')
    | MapW(x,ek,ev) -> 
      let (ek', st') = step_expr (ek, st) in 
      CmdSt(MapW(x,ek',ev), st')
    
    | Seq(c1,c2) -> (match step_cmd (CmdSt(c1,st)) with
        | St st1 -> CmdSt(c2,st1)
        | (Reverted _ | Returned _) as s -> s
        | CmdSt(c1',st1) -> CmdSt(Seq(c1',c2),st1))

    | If(e,c1,c2) when is_val e -> (match exprval_of_expr e with
        | Bool true  -> CmdSt(c1,st)
        | Bool false -> CmdSt(c2,st)
        | _ -> Reverted "if: type error")
    | If(e,c1,c2) -> 
        let (e', st') = step_expr (e, st) in
        CmdSt(If(e',c1,c2), st')

    | Send(ercv,eamt) when is_val ercv && is_val eamt -> 
      if leq_mutability (get_mutability st) View then
        failwith "Cannot transfer ETH in pure or view function"
      else 
        let rcv = addr_of_expr ercv in 
        let amt = int_of_expr eamt in
        let from = (List.hd st.callstack).callee in 
        let from_bal = (st.accounts from).balance in
        if Z.lt from_bal amt then Reverted "insufficient balance" else
        let () = check_value_transfer st rcv amt in
        let from_state =  { (st.accounts from) with balance = Z.sub from_bal amt } in
        if exists_account st rcv then
          let rcv_state = { (st.accounts rcv) with balance = Z.add (st.accounts rcv).balance amt } in
          let st' = { st with accounts = st.accounts |> bind rcv rcv_state |> bind from from_state} in
          match rcv_state.code with
          | None -> St st'
          | Some c ->
            (* transfer to a contract: executes its receive() (or, if it has
               no receive(), its fallback()) under the restrictions of the
               2300 gas stipend (see Sysstate). If it reverts, so does the transfer *)
            (match dispatch c None with
            | None -> Reverted ("transfer: contract at " ^ rcv ^ " has no receive or fallback function")
            | Some (fd, _) when get_mutability_of_fun fd <> Payable -> Reverted ("transfer: receive/fallback function at " ^ rcv ^ " is not payable")
            | Some (fdecl, _) ->
              let locals = botenv 
                |> bind "msg.sender" (Addr from) 
                |> bind "msg.value" (Uint amt) in
              let fr' = { callee = rcv; callee_fun = fdecl; locals = [locals] } in
              let callstack = fr' :: st'.callstack in
              let stipend = match st'.stipend with
                | Some d -> Some d  (* cannot happen: nested transfers send ETH *)
                | None -> Some (List.length callstack) in
              CmdSt(ExecProcCall(get_cmd_from_fun fdecl), { st' with callstack; stipend }))
        else
          let rcv_state = { balance = amt; storage = botenv; code = None; } in
          St { st with accounts = st.accounts |> bind rcv rcv_state |> bind from from_state; active = rcv::st.active }

    (* selfdestruct(e), as in the EVM since Cancun (EIP-6780): the whole balance
       of the contract is sent to e, without executing the code of e, and the
       call frame ends (with no returned values). The contract is not deleted:
       in tinysol, a contract is never created in the same transaction in
       which it self-destructs (selfdestruct is not allowed in constructors).
       Hence, if e is the contract itself, the balance does not change *)
    | SelfDestruct(e) when is_val e ->
      if leq_mutability (get_mutability st) View then
        failwith "Cannot selfdestruct in pure or view function"
      else if st.stipend <> None then
        (* SELFDESTRUCT costs at least 5000 gas *)
        stipend_error "selfdestruct"
      else
        let self = (List.hd st.callstack).callee in
        let ben = addr_of_expr e in
        if ben = self then Returned ([], st) else
        let amt = lookup_balance self st in
        let self_state = { (st.accounts self) with balance = Z.zero } in
        let accounts = st.accounts |> bind self self_state in
        if exists_account st ben then
          let ben_state = { (st.accounts ben) with balance = Z.add (st.accounts ben).balance amt } in
          Returned ([], { st with accounts = accounts |> bind ben ben_state })
        else
          let ben_state = { balance = amt; storage = botenv; code = None } in
          Returned ([], { st with accounts = accounts |> bind ben ben_state; active = ben :: st.active })
    | SelfDestruct(e) ->
        let (e', st') = step_expr (e, st) in
        CmdSt(SelfDestruct e', st')

    | Send(ercv,eamt) when is_val ercv -> 
        let (eamt', st') = step_expr (eamt, st) in
        CmdSt(Send(ercv,eamt'), st')

    | Send(ercv,eamt) -> 
        let (ercv', st') = step_expr (ercv, st) in
        CmdSt(Send(ercv',eamt), st')

    | Req(e) when is_val e -> 
        let b = bool_of_expr e in 
        if b then St st else Reverted "require condition is false"
    | Req(e) -> 
      let (e', st') = step_expr (e, st) in CmdSt(Req(e'), st')

    (* return e1, ..., en: a component can be a tuple (e.g., return this.f();) *)
    | Return(el) when List.for_all is_val el -> 
      Returned (List.concat_map (function TupleVal vl -> List.map exprval_of_expr vl | v -> [exprval_of_expr v]) el, st)
    | Return(el) -> let (el', st') = step_expr_list (el, st) in CmdSt(Return(el'), st')
    
    | Block(vdl,c) ->
        let r' = List.fold_left (fun acc vd ->
          match vd.ty with
            (* local variables are initialized with the default values of their types *)
            | VarT(t)            -> acc |> bind vd.name (default_var_value t)
            | MapT(_) -> failwith "mappings cannot be used in local declarations" 
        ) botenv vdl in
        let fr,frl = (List.hd st.callstack),(List.tl st.callstack) in
        let fr' = { fr with locals = r'::fr.locals } in
        CmdSt(ExecBlock c, { st with callstack = fr'::frl })

    | ExecBlock(c) -> (match step_cmd (CmdSt(c,st)) with
        | St st -> St (pop_locals st)
        | Reverted s -> Reverted s
        | Returned (v, st1) -> Returned (v, pop_locals st1)
        | CmdSt(c1',st1) -> CmdSt(ExecBlock(c1'),st1))

    | Decl _ -> assert(false) (* should not happen after blockify *)

    | ProcCall(e_to,f,e_value,e_args) when is_val e_to && is_val e_value && List.for_all is_val e_args ->
        (* retrieve function declaration *)
        let txfrom = (List.hd (st.callstack)).callee in 
        let txto   = addr_of_expr e_to in
        let txvalue  = int_of_expr e_value in
        let () = check_value_transfer st txto txvalue in
        let txargs = List.map (fun arg -> exprval_of_expr arg) e_args in
        if Z.lt (lookup_balance txfrom st) txvalue then 
          Reverted ("sender " ^ txfrom ^ " has not sufficient wei balance")
        else
        let from_state = 
          { (st.accounts txfrom) with balance = Z.sub (st.accounts txfrom).balance txvalue } in
        let to_state  = 
          { (st.accounts txto) with balance = Z.add (st.accounts txto).balance txvalue } in 
        (* if the called contract has no function f, its fallback() is executed *)
        let fdecl_opt = match find_fun_in_sysstate st txto f with
          | Some fd -> Some (fd, false)
          | None -> (match (st.accounts txto).code with
            | Some c -> Option.map (fun fd -> (fd, true)) (find_fun_in_contract c "fallback")
            | None -> None) in
        (match fdecl_opt with
        | None -> Reverted ("function " ^ f ^ " not found at address " ^ txto)
        | Some (fdecl, _) when Z.sign txvalue > 0 && get_mutability_of_fun fdecl <> Payable ->
          Reverted "sending ETH to a non-payable function"
        | Some (fdecl, special) ->
        let txargs = if special then [] else txargs in
        (* setup new stack frame *)
        let xl = get_var_decls_from_fun fdecl in
        let xl',vl' =
          { ty=VarT(AddrBT false); name="msg.sender"; } :: 
          { ty=VarT(UintBT); name="msg.value"; } :: xl,
          Addr txfrom :: 
          Uint txvalue :: txargs
        in
        let fr' = { callee = txto; callee_fun = fdecl; locals = [bind_fargs_aargs xl' vl'] } in
        let st' = { accounts = st.accounts 
                      |> bind txfrom from_state
                      |> bind txto to_state; 
                    callstack = fr' :: st.callstack;
                    blocknum = st.blocknum;
                    active = st.active;
                    stipend = st.stipend;
                    checkpoints = st.checkpoints } in
        let c = get_cmd_from_fun fdecl in
        CmdSt(ExecProcCall(c), st'))

    | ProcCall(e_to,f,e_value,e_args) when is_val e_to && is_val e_value -> 
      let (e_args', st') = step_expr_list (e_args, st) in 
      CmdSt(ProcCall(e_to,f,e_value,e_args'), st')

    | ProcCall(e_to,f,e_value,e_args) when is_val e_to -> 
      let (e_value', st') = step_expr (e_value, st) in 
      CmdSt(ProcCall(e_to,f,e_value',e_args), st')

    | ProcCall(e_to,f,e_value,e_args) -> 
      let (e_to', st') = step_expr (e_to, st) in 
      CmdSt(ProcCall(e_to',f,e_value,e_args), st')

    | ExecProcCall(c) -> (match step_cmd (CmdSt(c,st)) with
      | Returned (vl, st1) when returned_too_few vl st1 -> Reverted returned_too_few_msg
      | St st
      | Returned (_, st) -> St (pop_frame st)
      | Reverted s -> Reverted s
      | CmdSt(c1',st1) -> CmdSt(ExecProcCall(c1'),st1))
  )

(* Recursively evaluate expression until it reaches a value (might not terminate) *)

let eval_expr (st : sysstate) (e : expr) : exprval = 
  let rec eval st e =
    if is_val e then exprval_of_expr e
    else let (e', st') = step_expr (e, st) in eval st' e'
  in eval st (fold_literals_expr e)

(* converts the initializer of a state variable to its declared type.
   The parser represents every integer literal as Int, so e.g. the initializer
   of "uint constant x = 1" must be turned into a Uint. *)
let init_var_value (t : base_type) (v : exprval) : exprval = match t, v with
  | UintBT, Int n when Word.fits_uint n -> Uint n
  | UintBT, Int _ -> failwith "initializer out of the range of uint"
  | IntBT, Uint n when Word.fits_int n -> Int n
  | IntBT, Uint _ -> failwith "initializer out of the range of int"
  | _ -> v

(* initialized the contract storage upon deployment *)
let init_storage (Contract(_,_,vdl,_)) : ide -> exprval =
  List.fold_left (fun acc (vd : var_decl) ->
    let (x,v) = (match vd.ty with
      | VarT(t)     -> (vd.name, match vd.init_value with
          | None -> default_var_value t
          | Some v -> init_var_value t v)
      | MapT(_,tv)  -> (vd.name, Map (fun _ -> (default_var_value tv)))
    )
    in bind x v acc) 
  botenv 
  vdl 

let init_sysstate = { 
    accounts = (fun a -> failwith ("account " ^ a ^ " unbound")); 
    callstack = [];
    blocknum = 0;
    active = []; 
    stipend = None;
    checkpoints = [];
}

(* Executes a command until it reaches a final state (St, Reverted or Returned).
   There is no bound on the number of steps: the execution might not terminate
   (e.g., infinite recursion through calls) *)
let exec_cmd (c : cmd) (st : sysstate) : exec_state =
  let rec run s = match s with
    | CmdSt _ -> run (step_cmd s)
    | _ -> s
  in run (CmdSt (fold_literals_cmd c,st))

(* The functions below bound the number of steps. They are not part of the
   semantics: they are only used by tools (step-by-step tests, test runner) *)

(* Executes at most n_steps steps of a command; the result might not be final *)
let exec_cmd_steps (n_steps : int) (c : cmd) (st : sysstate) : exec_state =
  let rec run n s = match s with
    | CmdSt _ when n > 0 -> run (n-1) (step_cmd s)
    | _ -> s
  in run n_steps (CmdSt (fold_literals_cmd c,st))

(* Raised by a tool when an execution exceeds its step limit: the outcome
   of the execution is unknown (it is not a revert) *)
exception Step_limit

(* Like exec_cmd, but raises Step_limit after n_steps steps *)
let exec_cmd_bounded (n_steps : int) (c : cmd) (st : sysstate) : exec_state =
  match exec_cmd_steps n_steps c st with
  | CmdSt _ -> raise Step_limit
  | s -> s

let trace_cmd n_steps (c:cmd) (st : sysstate) : exec_state list =
  let rec trace_rec_cmd n t =
    if n<=0 then [t]
    else try
        let t' = step_cmd t
        in t::(trace_rec_cmd (n-1) t')
      with NoRuleApplies -> [t]
  in trace_rec_cmd n_steps (CmdSt(fold_literals_cmd c,st))


(******************************************************************************)
(* Funds an account in a system state. Creates account if it does not exist   *)
(******************************************************************************)

let faucet (a : addr) (n : Z.t) (st : sysstate) : sysstate = 
  if exists_account st a then 
    let as' = { (st.accounts a) with balance = Z.add n (st.accounts a).balance } in
    { st with accounts = bind a as' st.accounts }
  else
    let as' = { balance = n; storage = botenv; code = None; } in
    { st with accounts = bind a as' st.accounts; active = a::st.active }


(******************************************************************************)
(* Executes steps of a transaction in a system state, returning a trace       *)
(******************************************************************************)

(* Executes a transaction, using run to execute the body of the called function.
   exec_tx (below) is the semantics; tools can pass a bounded run (e.g., exec_cmd_bounded) *)
let exec_tx_with (run : cmd -> sysstate -> exec_state) (tx: transaction) (st : sysstate) : (sysstate,string) result =
  if Z.sign tx.txvalue < 0 then
    Error ("trying to send a negative amount of tokens")
  else if not (exists_account st tx.txsender) then 
    Error ("sender address " ^ tx.txsender ^ " does not exist")
  else if Z.lt (st.accounts tx.txsender).balance tx.txvalue then
    Error ("sender address " ^ tx.txsender ^ " has not sufficient balance")
  else if not (exists_account st tx.txto) && tx.txfun <> "constructor" then
    Error ("to address " ^ tx.txto ^ " does not exist")
  else if has_code st tx.txto && tx.txfun = "constructor" then
    Error ("calling constructor in already deployed contract at address " ^ tx.txto) 
  else try (
    let (sender_state : account_state) = 
      { (st.accounts tx.txsender) with balance = Z.sub (st.accounts tx.txsender).balance tx.txvalue } in
    (* updates state of "to" address. A deploy transaction deploys the contract,
       also at an address that already holds an account without code (e.g., one
       that has received ETH before the deployment): its balance is kept *)
    let (to_state : account_state),(deploy : bool) = 
      if tx.txfun <> "constructor"
      then    { (st.accounts tx.txto) with balance = Z.add (st.accounts tx.txto).balance tx.txvalue }, 
              false (* deploy=false ==> cannot call constructor *) 
      else (match tx.txargs with 
        | Addr(code)::_ ->
            let c = (try code |> parse_contract |> preprocess_contract |> add_getters
              with Failure msg -> failwith ("exec_tx: cannot deploy contract: " ^ msg)
                 | ex -> failwith ("exec_tx: cannot deploy contract: " ^ Printexc.to_string ex)) in
            let c = fold_literals_contract c in
            { balance = Z.add (lookup_balance tx.txto st) tx.txvalue; storage = init_storage c; code = Some c }, 
            true (* deploy=true ==> must call constructor *)
        | _ -> failwith "exec_tx: the first parameter of a deploy transaction must be the contract code")
    in
    (* executes the called function *)
    match to_state.code with
    | None -> Error "Called address is not a contract"
    | Some src -> 
      (* a transaction calling a function that does not exist executes fallback(), if any *)
      let fd_found, tx = match find_fun_in_contract src tx.txfun with
        | None when not deploy -> (match find_fun_in_contract src "fallback" with
          | Some fb -> Some fb, { tx with txargs = [] }
          | None -> None, tx)
        | fd_opt -> fd_opt, tx in
      (match fd_found with
      | None when (not deploy) -> 
        Error ("Contract at address " ^ tx.txto ^ " has no function named " ^ tx.txfun)
      | None -> (* deploy a contract with no constructor (non-payable) *)
        if Z.sign tx.txvalue > 0 then 
          Error "The deployed contract should have a payable constructor if you send value"
        else
          Ok { accounts = st.accounts 
              |> bind tx.txsender sender_state
              |> bind tx.txto to_state; 
            callstack = st.callstack;
            blocknum = st.blocknum;
            active = if List.mem tx.txto st.active then st.active else tx.txto :: st.active;
            stipend = None;
            checkpoints = [] }
      | Some (Proc(_,xl,c,_,m,_) as fd)
      | Some (Constr(xl,c,m) as fd) ->
        if m<>Payable && Z.sign tx.txvalue > 0 then 
            Error "sending ETH to a non-payable function"
        else
          let xl',vl' =
            if deploy then match tx.txargs with 
              _::al -> 
              { ty=VarT(AddrBT false); name="msg.sender"; } ::
              { ty=VarT(UintBT); name="msg.value"; } :: xl
              ,
              Addr tx.txsender :: 
              Uint tx.txvalue :: 
              al
              | _ -> assert(false) (* should never happen *)
            else
              { ty=VarT(AddrBT false); name="msg.sender"; } :: 
              { ty=VarT(UintBT); name="msg.value"; } :: xl,
              Addr tx.txsender :: Uint tx.txvalue :: tx.txargs
          in
          let fr' = { callee = tx.txto; callee_fun = fd; locals = [bind_fargs_aargs xl' vl'] } in
          let st' = { accounts = st.accounts 
                        |> bind tx.txsender sender_state
                        |> bind tx.txto to_state; 
                      callstack = fr' :: st.callstack;
                      blocknum = st.blocknum;
                      active = if deploy && not (List.mem tx.txto st.active) then tx.txto :: st.active else st.active;
                      stipend = None;
                      checkpoints = [] } in
          try (match run c st' with
            | St st''
            | Returned (_, st'') -> Ok (st'' |> pop_callstack)
            | Reverted msg -> Error msg  (* if the command reverts, the new state is st *)
            | CmdSt _ -> assert false    (* run only returns final states *)
          )
          with
          | Step_limit -> raise Step_limit (* unknown outcome: not a revert *)
          | _ as ex -> Error (Printexc.to_string ex) (* exception thrown during execution of command => revert *)
    ) (* match *)
  ) (* try *)
  with
  | Step_limit -> raise Step_limit
  | _ as ex -> Error (Printexc.to_string ex)

(* Semantics of transactions. There is no bound on the number of steps *)
let exec_tx (tx: transaction) (st : sysstate) : (sysstate,string) result =
  exec_tx_with exec_cmd tx st

let exec_tx_list (txl : transaction list) (st : sysstate) = 
  List.fold_left 
  (fun sti tx -> match exec_tx tx sti with 
    | Ok sti' -> sti' 
    | Error _ -> sti) 
  st
  txl

(******************************************************************************)
(*                       Deploys a contract in a system state                 *)
(******************************************************************************)

let deploy_contract (tx : transaction) (src : string) (st : sysstate) : sysstate =
  if has_code st tx.txto then 
    failwith ("deploy_contract: address " ^ tx.txto ^ " already bound in sysstate")
  else if tx.txfun <> "constructor" then
    failwith ("deploy_contract: deploying a contract must call the constructor")
  else let tx' = { tx with txargs = Addr(src) :: tx.txargs }
  in match exec_tx tx' st with
    | Ok st' -> st'
    | Error _ -> st
