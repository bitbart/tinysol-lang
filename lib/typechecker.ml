open Ast
open Utils
open Prettyprint

(* Types for expressions are a refinement of variable declaration types, 
 * since we want to give more specific types to integer constants in order
 * to have a smoother treatment of int and uint types 
 *)
type exprtype = 
  | BoolConstET of bool
  | BoolET
  | IntConstET of Z.t     (* integer literal (arbitrary precision) *)
  | RatConstET of Q.t     (* literal whose value is not an integer *)
  | IntET
  | UintET
  | AddrET of bool
  | EnumET of ide
  | ContractET of ide
  | MapET of exprtype * exprtype

let rec string_of_exprtype = function
  | BoolConstET b   -> "bool " ^ (if b then "true" else "false")
  | BoolET          -> "bool"
  | IntConstET n    -> "int_const " ^ Z.to_string n
  | RatConstET q    -> "rational_const " ^ Q.to_string q
  | IntET           -> "int"
  | UintET          -> "uint"
  | AddrET p        -> "address" ^ (if p then " payable" else "")
  | EnumET x        -> x
  | ContractET x    -> x
  | MapET(t1,t2)    -> string_of_exprtype t1 ^ " => " ^ string_of_exprtype t2

(* the result of the contract typechecker is either:
  - Ok():       if all static checks passed
  - Error log:  if some checks did not pass; the log collects all the errors found 
 *)
type typecheck_result = (unit,exn list) result

(* >> merges two contract typechecker results *)
let (>>)  (out1 : typecheck_result) (out2 : typecheck_result) : typecheck_result =
  match out1 with
  | Ok () -> out2
  | Error log1 -> match out2 with 
    | Ok () -> Error log1 
    | Error log2 -> Error (log1 @ log2)

(* the result of the expression typechecker is either:
  - Ok(t):      if all static checks passed, and t is the inferred type of the expression
  - Error log:  if some checks did not pass; the log collects all the errors found 
 *)

type typecheck_expr_result = (exprtype,exn list) result

(* >>+ merges two expression typechecker results *)
let (>>+)  (out1 : typecheck_expr_result) (out2 : typecheck_expr_result) : typecheck_expr_result =
  match out1,out2 with
  | Ok _,Ok _ -> assert(false) (* should not happen *)
  | Ok _, Error log2 -> Error log2
  | Error log1, Ok _ -> Error log1 
  | Error log1,Error log2 -> Error (log1 @ log2)

(* boring cast from expression typechecker result to contract typechecker result*)
let typeckeck_result_from_expr_result (out : typecheck_expr_result) : typecheck_result =
  match out with
  | Error log -> Error log
  | Ok(_) -> Ok()

(* The following exceptions represent the all possible errors detected by the typechecker *)
exception TypeError of ide * expr * exprtype * exprtype
exception NotMapError of ide * expr
exception ImmutabilityError of ide * ide
exception ConstantAssignError of ide * ide
exception StateVarDeclError of ide * string
exception UndeclaredVar of ide * ide
exception MultipleDecl of ide
exception MultipleLocalDecl of ide * ide
exception EnumNameNotFound of ide * ide
exception EnumOptionNotFound of ide * ide * ide
exception EnumDupName of ide
exception EnumDupOption of ide * ide
exception MapInLocalDecl of ide * ide
exception FunMutabilityError of ide * fun_mutability_t * fun_mutability_t 
exception FunNotFoundError of ide 
exception ReceiveError of string
exception FallbackError of string
exception LowCallError of ide * string
exception DivisionByZero of ide * expr
exception ReturnArityError of ide * int * int
exception DeconsError of ide * string
exception CallError of ide * string

let logfun f s = "(" ^ f ^ ")\t" ^ s 

(* Prettyprinting of typechecker errors *)

let string_of_fun_mutability = function
  | Pure -> "pure" | View -> "view" | Payable -> "payable" | NonPayable -> "nonpayable"

let string_of_typecheck_error = function
| TypeError (f,e,t1,t2) -> 
    logfun f
    "expression " ^ (string_of_expr e) ^ 
    " has type " ^ string_of_exprtype t1 ^
    " but is expected to have type " ^ string_of_exprtype t2
| NotMapError (f,e) -> logfun f (string_of_expr e) ^ " is not a mapping"
| ImmutabilityError (f,x) -> logfun f "variable " ^ x ^ " was declared as immutable, but is used as mutable"
| ConstantAssignError (f,x) -> logfun f "cannot assign to constant variable " ^ x
| StateVarDeclError (x,msg) -> "state variable " ^ x ^ ": " ^ msg
| UndeclaredVar (f,x) -> logfun f "variable " ^ x ^ " is not declared"
| MultipleDecl x -> "variable " ^ x ^ " is declared multiple times"
| MultipleLocalDecl (f,x) -> logfun f "variable " ^ x ^ " is declared multiple times"
| EnumNameNotFound (f,x) -> logfun f "enum ^ " ^ x ^ " is not declared"
| EnumOptionNotFound (f,x,o) -> logfun f "enum option " ^ o ^ " is not found in enum " ^ x
| EnumDupName x -> "enum " ^ x ^ " is declared multiple times"
| EnumDupOption (x,o) -> "enum option " ^ o ^ " is declared multiple times in enum " ^ x
| MapInLocalDecl (f,x) -> logfun f "mapping " ^ x ^ " not admitted in local declaration" 
| FunMutabilityError (f,m_declared,m_inferred) -> logfun f "function mutability declared as " ^ (string_of_fun_mutability m_declared) ^ " but inferred as " ^ (string_of_fun_mutability m_inferred)
| FunNotFoundError (f) -> logfun f "function not found"
| ReceiveError msg -> logfun "receive" msg
| FallbackError msg -> logfun "fallback" msg
| LowCallError (f,msg) -> logfun f msg
| DeconsError (f,msg) -> logfun f msg
| CallError (f,msg) -> logfun f msg
| ReturnArityError (f,n,m) -> logfun f "returning " ^ string_of_int n ^ " values, but " ^ string_of_int m ^ " are declared"
| DivisionByZero (f,e) -> logfun f "division by zero in expression " ^ (string_of_expr e)
| ex -> Printexc.to_string ex

let exprtype_of_decltype = function
  | IntBT         -> IntET
  | UintBT        -> UintET
  | BoolBT        -> BoolET
  | AddrBT(b)     -> AddrET(b)
  | EnumBT x      -> EnumET x
  | ContractBT x  -> ContractET x 
  | UnknownBT _   -> assert(false) (* should not happen after preprocessing *)

(* typechecker functions take as input an environment, consisting of:
  - svars:      the state variables 
  - lvars:      the local variables (including the parameters of the function)
  - cname:      the name of the contract being typechecked
  - funs:       its functions
  - contracts:  the other contracts (to typecheck calls to their functions)
  For historical reasons, its type is called all_var_decls.
*)

type all_var_decls = {
  svars : var_decl list;
  lvars : local_var_decl list;
  cname : ide;
  funs : fun_decl list;
  contracts : contract list;
}

let get_state_var_decls (avdl : all_var_decls) : var_decl list = avdl.svars
let get_local_var_decls (avdl : all_var_decls) : local_var_decl list = avdl.lvars

(* adds a list of local variables to all_var_decls *)
let push_local_decls (avdl : all_var_decls) new_lvdl = 
  { avdl with lvars = new_lvdl @ avdl.lvars }

(* the functions of contract c, if it is known *)
let funs_of_contract (avdl : all_var_decls) (c : ide) : fun_decl list option =
  if c = avdl.cname then Some avdl.funs
  else List.find_map (fun (Contract(c',_,_,fdl)) -> if c' = c then Some fdl else None) avdl.contracts

(* the function g of contract c that can be called externally (receive and fallback cannot be called by name) *)
let find_fun (fdl : fun_decl list) (g : ide) : fun_decl option =
  List.find_opt (function Proc(h,_,_,_,_,_) -> h = g && h <> "receive" && h <> "fallback" | Constr _ -> false) fdl

(* a contract can receive ETH if it has a receive() or a payable fallback() *)
let can_receive_eth (fdl : fun_decl list) : bool =
  List.exists (function 
    | Proc("receive",_,_,_,_,_) -> true 
    | Proc("fallback",_,_,_,Payable,_) -> true 
    | _ -> false) fdl

let lookup_type (x : ide) (avdl : all_var_decls) : exprtype option =
  if x="msg.sender" then Some (AddrET false)
  else if x="msg.value" then Some UintET else
  (* first lookup the local variables *)
  avdl 
  |> get_local_var_decls 
  |> List.map (fun (vd : local_var_decl) -> match vd.ty with
    | VarT(t)   -> (exprtype_of_decltype t),vd.name 
    | MapT(tk,tv) -> MapET(exprtype_of_decltype tk, exprtype_of_decltype tv),vd.name)
  |> List.fold_left
  (fun acc (t,y) -> if acc=None && x=y then Some t else acc)
  None
  |>
  fun res -> match res with
    | Some t -> Some t
    | None -> (* if not found, lookup the state variables *)
      avdl 
      |> get_state_var_decls  
      |> List.map (fun (vd : var_decl) -> match vd.ty with
        | VarT(t)   -> (exprtype_of_decltype t),vd.name 
        | MapT(tk,tv) -> MapET(exprtype_of_decltype tk, exprtype_of_decltype tv),vd.name)
      |> List.fold_left
      (fun acc (t,y) -> if acc=None && x=y then Some t else acc)
      None

let rec dup = function 
  | [] -> None
  | x::l -> if List.mem x l then Some x else dup l

(* no_dup_var_decls:
    checks that no variables are declared multiple times
 *)
let no_dup_var_decls vdl = 
  vdl 
  |> List.map (fun (vd : var_decl) -> vd.name) 
  |> dup
  |> fun res -> match res with None -> Ok () | Some x -> Error ([MultipleDecl x])  

let no_dup_local_var_decls f vdl = 
  vdl 
  |> List.map (fun (vd : local_var_decl) -> vd.name) 
  |> dup
  |> fun res -> match res with None -> Ok () | Some x -> Error ([MultipleLocalDecl (f,x)])  

let no_dup_fun_decls vdl = 
  vdl 
  |> List.map (fun fd -> match fd with 
    | Constr(_) -> "constructor"
    | Proc(f,_,_,_,_,_) -> f) 
  |> dup
  |> fun res -> match res with None -> Ok () | Some x -> Error ([MultipleDecl x])  

let subtype t0 t1 = match t1 with
  | BoolConstET _ -> (match t0 with BoolConstET _ -> true | _ -> false) 
  | BoolET -> (match t0 with BoolConstET _ | BoolET -> true | _ -> false) 
  | IntConstET _ -> (match t0 with IntConstET _ -> true | _ -> false)
  (* as in Solidity, a literal is implicitly convertible to uint256/int256 iff it fits *)
  | UintET -> (match t0 with IntConstET n -> Word.fits_uint n | UintET -> true | _ -> false)
  | IntET -> (match t0 with IntConstET n -> Word.fits_int n | IntET -> true | _ -> false) (* uint is not convertible to int *)
  (* address payable is implicitly convertible to address, but not vice versa *)
  | AddrET b1 -> (match t0 with AddrET b0 -> b0 || not b1 | _ -> false)
  | _ -> t0 = t1

(* Literals have arbitrary precision: arithmetic between literal types is
   exact, over the rationals. A literal type is IntConstET when its value is
   an integer, and RatConstET otherwise. Since RatConstET is a subtype of no
   other type, a non-integer literal can only be combined with other literals. *)

let const_q = function
  | IntConstET n -> Some (Q.of_bigint n)
  | RatConstET q -> Some q
  | _ -> None

let exprtype_of_q (q : Q.t) : exprtype =
  if Z.equal (Q.den q) Z.one then IntConstET (Q.num q)
  else RatConstET q

(* comparison between literal types. As in Solidity, a non-integer literal
   can only be compared with a literal with the same value (i.e., same type) *)
let const_cmp op t1 t2 = match t1, t2, const_q t1, const_q t2 with
  | IntConstET _, IntConstET _, Some q1, Some q2 -> Some (BoolConstET (op (Q.compare q1 q2) 0))
  | _, _, Some q1, Some q2 when Q.equal q1 q2 -> Some (BoolConstET (op 0 0))
  | _ -> None

let is_rat = function RatConstET _ -> true | _ -> false

let rec typecheck_expr (f : ide) (edl : enum_decl list) vdl = function
  | BoolConst b -> Ok (BoolConstET b)

  | IntConst n -> Ok (IntConstET n)

  | IntVal _ | UintVal _ -> assert(false) (* these expressions only occur at runtime *)

  | AddrConst _ -> Ok (AddrET false)

  | BlockNum -> Ok(UintET)

  (* as in Solidity, this has the type of the current contract *)
  | This -> Ok(ContractET vdl.cname)

  | Var x -> (match lookup_type x vdl with
    | Some t -> Ok(t)
    | None -> Error [UndeclaredVar (f,x)])

  | MapR(e1,e2) -> (match (typecheck_expr f edl vdl e1, typecheck_expr f edl vdl e2) with
    | Ok(MapET(t1k,t1v)),Ok(t2) when t2 = t1k -> Ok(t1v) 
    | Ok(MapET(t1k,_)),Ok(t2) -> Error [TypeError (f,e2,t2,t1k)]
    | _ -> Error [NotMapError(f,e1)]
    )

  | BalanceOf(e) -> (match typecheck_expr f edl vdl e with
        Ok(AddrET(_)) -> Ok(UintET)
      | Ok(t) -> Error [TypeError (f,e,t,AddrET(false))]
      | _ as err -> err)

  | Not(e) -> (match typecheck_expr f edl vdl e with
      | Ok(BoolConstET b) -> Ok(BoolConstET (not b))
      | Ok(BoolET) -> Ok(BoolET)
      | Ok(t) -> Error [TypeError (f,e,t,BoolET)]
      | _ as err -> err)

  | And(e1,e2) -> 
    (match (typecheck_expr f edl vdl e1,typecheck_expr f edl vdl e2) with
     (* errors in the operands are reported first *)
     | (Error _ as r1), r2 | r1, (Error _ as r2) -> r1 >>+ r2
     | Ok(BoolConstET false),Ok(t2) when subtype t2 BoolET -> Ok(BoolConstET false)
     | Ok(t1),Ok(BoolConstET false) when subtype t1 BoolET -> Ok(BoolConstET false)
     | Ok(t1),Ok(t2) when subtype t1 BoolET && subtype t2 BoolET -> Ok(BoolET)
     | Ok(t1),_ when not (subtype t1 BoolET) -> Error [TypeError (f,e1,t1,BoolET)]
     | _,Ok(t) -> Error [TypeError (f,e2,t,BoolET)])

  | Or(e1,e2) ->
    (match (typecheck_expr f edl vdl e1,typecheck_expr f edl vdl e2) with
     (* errors in the operands are reported first *)
     | (Error _ as r1), r2 | r1, (Error _ as r2) -> r1 >>+ r2
     | Ok(BoolConstET true),Ok(t2) when subtype t2 BoolET -> Ok(BoolConstET true)
     | Ok(t1),Ok(BoolConstET true) when subtype t1 BoolET -> Ok(BoolConstET true)
     | Ok(t1),Ok(t2) when subtype t1 BoolET && subtype t2 BoolET -> Ok(BoolET)
     | Ok(t1),_ when not (subtype t1 BoolET) -> Error [TypeError (f,e1,t1,BoolET)]
     | _,Ok(t2) -> Error [TypeError (f,e2,t2,BoolET)])

  | Add(e1,e2) ->
    (match (typecheck_expr f edl vdl e1,typecheck_expr f edl vdl e2) with
     (* errors in the operands are reported first *)
     | (Error _ as r1), r2 | r1, (Error _ as r2) -> r1 >>+ r2
     | Ok(t1),Ok(t2) when const_q t1 <> None && const_q t2 <> None ->
        Ok(exprtype_of_q (Q.add (Option.get (const_q t1)) (Option.get (const_q t2))))
     | Ok(t1),Ok(t2) when subtype t1 UintET && subtype t2 UintET -> Ok(UintET)
     | Ok(t1),Ok(t2) when subtype t1 IntET && subtype t2 IntET -> Ok(IntET)
     | Ok(t1),_ when not (subtype t1 IntET) -> Error [TypeError (f,e1,t1,IntET)]
     | _,Ok(t2) -> Error [TypeError (f,e2,t2,IntET)])

  | Sub(e1,e2) ->
    (match (typecheck_expr f edl vdl e1,typecheck_expr f edl vdl e2) with
     (* errors in the operands are reported first *)
     | (Error _ as r1), r2 | r1, (Error _ as r2) -> r1 >>+ r2
     | Ok(t1),Ok(t2) when const_q t1 <> None && const_q t2 <> None ->
        Ok(exprtype_of_q (Q.sub (Option.get (const_q t1)) (Option.get (const_q t2))))
     | Ok(t1),Ok(t2) when subtype t1 UintET && subtype t2 UintET -> Ok(UintET)
     | Ok(t1),Ok(t2) when subtype t1 IntET && subtype t2 IntET -> Ok(IntET)
     | Ok(t1),_ when not (subtype t1 IntET) -> Error [TypeError (f,e1,t1,IntET)]
     | _,Ok(t2) -> Error [TypeError (f,e2,t2,IntET)])

  | Mul(e1,e2) ->
    (match (typecheck_expr f edl vdl e1,typecheck_expr f edl vdl e2) with
     (* errors in the operands are reported first *)
     | (Error _ as r1), r2 | r1, (Error _ as r2) -> r1 >>+ r2
     | Ok(t1),Ok(t2) when const_q t1 <> None && const_q t2 <> None ->
        Ok(exprtype_of_q (Q.mul (Option.get (const_q t1)) (Option.get (const_q t2))))
     | Ok(t1),Ok(t2) when subtype t1 UintET && subtype t2 UintET -> Ok(UintET)
     | Ok(t1),Ok(t2) when subtype t1 IntET && subtype t2 IntET -> Ok(IntET)
     | Ok(t1),_ when not (subtype t1 IntET) -> Error [TypeError (f,e1,t1,IntET)]
     | _,Ok(t2) -> Error [TypeError (f,e2,t2,IntET)])

  | Div(e1,e2) ->
    (match (typecheck_expr f edl vdl e1,typecheck_expr f edl vdl e2) with
     (* errors in the operands are reported first *)
     | (Error _ as r1), r2 | r1, (Error _ as r2) -> r1 >>+ r2
     (* as in Solidity, division by zero is a static error only between literals *)
     | Ok(t1),Ok(t2) when const_q t1 <> None && const_q t2 = Some Q.zero -> Error [DivisionByZero (f,Div(e1,e2))]
     | Ok(t1),Ok(t2) when const_q t1 <> None && const_q t2 <> None ->
        Ok(exprtype_of_q (Q.div (Option.get (const_q t1)) (Option.get (const_q t2))))
     | Ok(t1),Ok(t2) when subtype t1 UintET && subtype t2 UintET -> Ok(UintET)
     | Ok(t1),Ok(t2) when subtype t1 IntET && subtype t2 IntET -> Ok(IntET)
     | Ok(t1),_ when not (subtype t1 IntET) -> Error [TypeError (f,e1,t1,IntET)]
     | _,Ok(t2) -> Error [TypeError (f,e2,t2,IntET)])

  | Eq(e1,e2) ->
    (match (typecheck_expr f edl vdl e1,typecheck_expr f edl vdl e2) with
     (* errors in the operands are reported first *)
     | (Error _ as r1), r2 | r1, (Error _ as r2) -> r1 >>+ r2
     | Ok(t1),Ok(t2) when const_cmp (=) t1 t2 <> None -> Ok(Option.get (const_cmp (=) t1 t2))
     | Ok(t1),Ok(t2) when is_rat t1 || is_rat t2 -> Error [TypeError (f,e2,t2,t1)]
     | Ok(t1),Ok(t2) when t1=t2-> Ok(BoolET)
     | Ok(t1),Ok(t2) when subtype t1 UintET && subtype t2 UintET -> Ok(BoolET)
     | Ok(t1),Ok(t2) when subtype t1 IntET && subtype t2 IntET -> Ok(BoolET)
     | Ok(t1),Ok(t2) when subtype t1 t2 || subtype t2 t1 -> Ok(BoolET) (* e.g., address vs address payable, bool vs true *)
     | Ok(t1),Ok(t2) -> Error [TypeError (f,e2,t2,t1)])

  | Neq(e1,e2) ->
    (match (typecheck_expr f edl vdl e1,typecheck_expr f edl vdl e2) with
     (* errors in the operands are reported first *)
     | (Error _ as r1), r2 | r1, (Error _ as r2) -> r1 >>+ r2
     | Ok(t1),Ok(t2) when const_cmp (<>) t1 t2 <> None -> Ok(Option.get (const_cmp (<>) t1 t2))
     | Ok(t1),Ok(t2) when is_rat t1 || is_rat t2 -> Error [TypeError (f,e2,t2,t1)]
     | Ok(t1),Ok(t2) when t1=t2-> Ok(BoolET)
     | Ok(t1),Ok(t2) when subtype t1 UintET && subtype t2 UintET -> Ok(BoolET)
     | Ok(t1),Ok(t2) when subtype t1 IntET && subtype t2 IntET -> Ok(BoolET)
     | Ok(t1),Ok(t2) when subtype t1 t2 || subtype t2 t1 -> Ok(BoolET) (* e.g., address vs address payable, bool vs true *)
     | Ok(t1),Ok(t2) -> Error [TypeError (f,e2,t2,t1)])

  | Leq(e1,e2) ->
    (match (typecheck_expr f edl vdl e1,typecheck_expr f edl vdl e2) with
     (* errors in the operands are reported first *)
     | (Error _ as r1), r2 | r1, (Error _ as r2) -> r1 >>+ r2
     | Ok(t1),Ok(t2) when const_cmp (<=) t1 t2 <> None -> Ok(Option.get (const_cmp (<=) t1 t2))
     | Ok(t1),Ok(t2) when is_rat t1 || is_rat t2 -> Error [TypeError (f,e2,t2,t1)]
     | Ok(EnumET x),Ok(EnumET y) when x = y -> Ok(BoolET)
     | Ok(t1),Ok(t2) when subtype t1 UintET && subtype t2 UintET -> Ok(BoolET)
     | Ok(t1),Ok(t2) when subtype t1 IntET && subtype t2 IntET -> Ok(BoolET)
     | Ok(t1),Ok(IntET) -> Error [TypeError (f,e1,t1,IntET)]
     | (_,Ok(t2)) -> Error [TypeError (f,e2,t2,IntET)])

  | Lt(e1,e2) ->
    (match (typecheck_expr f edl vdl e1,typecheck_expr f edl vdl e2) with
     (* errors in the operands are reported first *)
     | (Error _ as r1), r2 | r1, (Error _ as r2) -> r1 >>+ r2
     | Ok(t1),Ok(t2) when const_cmp (<) t1 t2 <> None -> Ok(Option.get (const_cmp (<) t1 t2))
     | Ok(t1),Ok(t2) when is_rat t1 || is_rat t2 -> Error [TypeError (f,e2,t2,t1)]
     | Ok(EnumET x),Ok(EnumET y) when x = y -> Ok(BoolET)
     | Ok(t1),Ok(t2) when subtype t1 UintET && subtype t2 UintET -> Ok(BoolET)
     | Ok(t1),Ok(t2) when subtype t1 IntET && subtype t2 IntET -> Ok(BoolET)
     | Ok(t1),Ok(IntET) -> Error [TypeError (f,e1,t1,IntET)]
     | (_,Ok(t2)) -> Error [TypeError (f,e2,t2,IntET)])
    
  | Geq(e1,e2) ->
    (match (typecheck_expr f edl vdl e1,typecheck_expr f edl vdl e2) with
     (* errors in the operands are reported first *)
     | (Error _ as r1), r2 | r1, (Error _ as r2) -> r1 >>+ r2
     | Ok(t1),Ok(t2) when const_cmp (>=) t1 t2 <> None -> Ok(Option.get (const_cmp (>=) t1 t2))
     | Ok(t1),Ok(t2) when is_rat t1 || is_rat t2 -> Error [TypeError (f,e2,t2,t1)]
     | Ok(EnumET x),Ok(EnumET y) when x = y -> Ok(BoolET)
     | Ok(t1),Ok(t2) when subtype t1 UintET && subtype t2 UintET -> Ok(BoolET)
     | Ok(t1),Ok(t2) when subtype t1 IntET && subtype t2 IntET -> Ok(BoolET)
     | Ok(t1),Ok(IntET) -> Error [TypeError (f,e1,t1,IntET)]
     | (_,Ok(t2)) -> Error [TypeError (f,e2,t2,IntET)])

  | Gt(e1,e2) ->
    (match (typecheck_expr f edl vdl e1,typecheck_expr f edl vdl e2) with
     (* errors in the operands are reported first *)
     | (Error _ as r1), r2 | r1, (Error _ as r2) -> r1 >>+ r2
     | Ok(t1),Ok(t2) when const_cmp (>) t1 t2 <> None -> Ok(Option.get (const_cmp (>) t1 t2))
     | Ok(t1),Ok(t2) when is_rat t1 || is_rat t2 -> Error [TypeError (f,e2,t2,t1)]
     | Ok(EnumET x),Ok(EnumET y) when x = y -> Ok(BoolET)
     | Ok(t1),Ok(t2) when subtype t1 UintET && subtype t2 UintET -> Ok(BoolET)
     | Ok(t1),Ok(t2) when subtype t1 IntET && subtype t2 IntET -> Ok(BoolET)
     | Ok(t1),Ok(IntET) -> Error [TypeError (f,e1,t1,IntET)]
     | (_,Ok(t2)) -> Error [TypeError (f,e2,t2,IntET)])

  | IfE(e1,e2,e3) ->
    (match (typecheck_expr f edl vdl e1,typecheck_expr f edl vdl e2, typecheck_expr f edl vdl e3) with
     | Ok(BoolConstET true),Ok(t2),_ -> Ok(t2)
     | Ok(BoolConstET false),_,Ok(t3) -> Ok(t3)
     | Ok(BoolET),Ok(t2),Ok(t3) when subtype t2 t3 -> Ok(t3)
     | Ok(BoolET),Ok(t2),Ok(t3) when subtype t3 t2 -> Ok(t2)
     | Ok(BoolET),Ok(t2),Ok(t3) -> Error [TypeError (f,e3,t3,t2)]
     | Ok(t1),_,_ -> Error [TypeError (f,e1,t1,BoolET)]
     | err1,err2,err3 -> err1 >>+ err2 >>+ err3)

  | IntCast(e) -> (match typecheck_expr f edl vdl e with
      | Ok(IntConstET n) when Word.fits_int n -> Ok(IntET)
      | Ok(IntET) | Ok(UintET) | Ok(EnumET _) -> Ok(IntET)
      | Ok(t) -> Error [TypeError (f,e,t,IntET)]
      | err -> err)

  | UintCast(e) -> (match typecheck_expr f edl vdl e with
      | Ok(IntConstET n) when Word.fits_uint n -> Ok(IntConstET n) 
      | Ok(IntET) | Ok(UintET) | Ok(EnumET _) -> Ok(UintET)
      | Ok(t) -> Error [TypeError (f,e,t,IntET)]
      | err -> err)

  | AddrCast(e) -> (match typecheck_expr f edl vdl e with
      | Ok(AddrET(b))     -> Ok(AddrET b)
      | Ok(ContractET _)  -> Ok(AddrET false)
      (* as in Solidity, only literals (not int/uint values) can be converted to address *)
      | Ok(IntConstET _)  -> Ok(AddrET false) 
      | Ok(t)             -> Error [TypeError (f,e,t,IntET)] 
      | err               -> err)

  | PayableCast(e) -> (match typecheck_expr f edl vdl e with
      | Ok(AddrET _)      -> Ok(AddrET true)
      (* as in Solidity, payable(c) requires that the contract c can receive ETH *)
      | Ok(ContractET c)  -> (match funs_of_contract vdl c with
          | Some fdl when can_receive_eth fdl -> Ok(AddrET true)
          | Some _ -> Error [CallError (f, "payable(" ^ string_of_expr e ^ "): contract " ^ c ^ " cannot receive ETH (it has no receive() or payable fallback())")]
          | None -> Error [CallError (f, "contract " ^ c ^ " is not declared")])
      | Ok(IntConstET n) when Z.equal n Z.zero -> Ok(AddrET false)
      | Ok(t)             -> Error [TypeError (f,e,t,IntET)]
      | err               -> err)

  | EnumOpt(enum_name,option_name) -> 
      edl
      |> List.filter (fun (Enum(y,_)) -> y=enum_name)
      |> fun edl -> (match edl with [Enum(_,ol)] -> Some ol | _ -> None)  
      |> fun l_opt -> (match l_opt with 
        | None -> Error [EnumNameNotFound (f,enum_name)]
        | Some ol -> (match find_index (fun o -> o=option_name) ol with
          None -> Error [EnumOptionNotFound(f,enum_name,option_name)]
          | Some _ -> Ok(EnumET enum_name)))

  | EnumCast(x,e) -> (match typecheck_expr f edl vdl e with
      (* as in Solidity, a constant must denote one of the options *)
      | Ok(IntConstET n) when (match List.find_opt (fun (Enum(y,_)) -> y = x) edl with
          | Some (Enum(_,ol)) -> Z.sign n < 0 || Z.geq n (Z.of_int (List.length ol))
          | None -> false) -> Error [TypeError (f,e,IntConstET n,EnumET x)]
      | Ok(IntConstET _) | Ok(UintET) | Ok(IntET) -> Ok(EnumET x)
      | Ok(EnumET y) when x = y -> Ok(EnumET x)
      | Ok(t) -> Error [TypeError (f,e,t,IntET)]
      | err -> err)

  (* as in Solidity, a non-payable address cannot be converted to a contract that can receive ETH *)
  | ContractCast(x,e) -> (match typecheck_expr f edl vdl e with
      | Ok(AddrET false) when (match funs_of_contract vdl x with Some fdl -> can_receive_eth fdl | None -> false) ->
          Error [CallError (f, "conversion from non-payable address to contract " ^ x ^ ", which can receive ETH: use " ^ x ^ "(payable(" ^ string_of_expr e ^ "))")]
      | Ok(AddrET _) -> Ok(ContractET x)
      | Ok(ContractET y) when x = y -> Ok(ContractET x)
      | Ok(t) -> Error [TypeError (f,e,t,AddrET(false))]
      | err -> err)

  | UnknownCast(_) -> assert(false) (* should not happen after preprocessing *)
  (* a call in an expression must return exactly one value *)
  | FunCall(_,g,_,_) as e -> (match typecheck_call f edl vdl e with
      | Ok [t] -> Ok(exprtype_of_decltype t)
      | Ok [] -> Error [CallError (f, "function " ^ g ^ " does not return a value, so it cannot be used in an expression")]
      | Ok tl -> Error [CallError (f, "function " ^ g ^ " returns " ^ string_of_int (List.length tl) ^ " values: use a destructuring assignment (x1, ..., xn) = " ^ string_of_expr e)]
      | Error log -> Error log)

  | ExecFunCall(_) -> assert(false) (* this should not happen at static time *)

  (* a low-level call returns (bool, bytes): it can only occur in (b, ) = e; *)
  | LowCall(_) -> Error [LowCallError (f, "the result of a low-level call must be assigned as (bool b, ) = ... or (b, ) = ...")]

  | ExecLowCall(_) -> assert(false) (* this should not happen at static time *)
  | TupleVal(_) -> assert(false) (* this should not happen at static time *)

(* resolve_call f edl avdl e_to g: the function g of the contract e_to (in function f).
   As in Solidity:
   - e_to must have a contract type (this has the type of the current contract);
   - the contract must be declared, and g must be one of its public or external functions *)
and resolve_call (f : ide) (edl : enum_decl list) (vdl : all_var_decls) (e_to : expr) (g : ide) =
  match typecheck_expr f edl vdl e_to with
  | Error log -> Error log
  | Ok(ContractET c) -> (match funs_of_contract vdl c with
    | None -> Error [CallError (f, "contract " ^ c ^ " is not declared")]
    | Some fdl -> (match find_fun fdl g with
      | None -> Error [CallError (f, "function " ^ g ^ " is not declared in contract " ^ c)]
      | Some (Proc(_,_,_,(Private|Internal),_,_)) ->
          Error [CallError (f, "function " ^ g ^ " of contract " ^ c ^ " is not public or external, so it cannot be called as " ^ string_of_expr e_to ^ "." ^ g)]
      | Some fd -> Ok fd))
  | Ok(t) -> Error [CallError (f, "function " ^ g ^ " cannot be called on " ^ string_of_expr e_to ^ ", which has type " ^ string_of_exprtype t ^ " (convert it to a contract type)")]

(* typecheck_call f edl avdl e: typechecks the call e = e_to.g{value: e_value}(e_args) in function f,
   and gives the return types of g. As in Solidity:
   - the number and the types of the arguments must match those of the parameters;
   - ETH can only be sent to payable functions *)
and typecheck_call (f : ide) (edl : enum_decl list) (vdl : all_var_decls) (e : expr) =
  match e with
  | FunCall(e_to,g,e_value,e_args) -> (match resolve_call f edl vdl e_to g with
    | Error log -> Error log
    | Ok (Constr _) -> assert(false) (* find_fun only returns functions *)
    | Ok (Proc(_,al,_,_,m,ret)) ->
      (if List.length al <> List.length e_args then
         Error [CallError (f, "function " ^ g ^ " expects " ^ string_of_int (List.length al) ^ " arguments, but " ^ string_of_int (List.length e_args) ^ " are given")]
       else List.fold_left2 (fun acc (vd : local_var_decl) ea -> acc >> (match vd.ty, typecheck_expr f edl vdl ea with
         | VarT t, Ok(te) when subtype te (exprtype_of_decltype t) -> Ok ()
         | VarT t, Ok(te) -> Error [TypeError (f,ea,te,exprtype_of_decltype t)]
         | MapT _, _ -> Error [CallError (f, "mappings cannot be passed as arguments")]
         | _, res -> typeckeck_result_from_expr_result res)) (Ok ()) al e_args)
      >>
      (match typecheck_expr f edl vdl e_value with
        | Ok(t) when not (subtype t UintET) -> Error [TypeError (f,e_value,t,UintET)]
        | Ok(_) when e_value <> IntConst Z.zero && m <> Payable ->
            Error [CallError (f, "function " ^ g ^ " is not payable, so it cannot receive ETH")]
        | Ok(_) -> Ok ()
        | res -> typeckeck_result_from_expr_result res)
      |> (function Ok () -> Ok ret | Error log -> Error log))
  | _ -> assert(false)

(* check_assignable f x avdl: checks that the variable x can be assigned in function f.
   As in Solidity:
   - constant state variables cannot be assigned anywhere (not even in the constructor);
   - immutable state variables can only be assigned in the constructor
     (also when they have an initializer, and possibly multiple times: solc >= 0.8.21).
   Local variables (and parameters) shadow state variables with the same name. *)
let check_assignable (f : ide) (x : ide) (avdl : all_var_decls) : typecheck_result =
  if List.exists (fun (vd : local_var_decl) -> vd.name = x) (get_local_var_decls avdl) then Ok ()
  else match List.find_opt (fun (vd : var_decl) -> vd.name = x) (get_state_var_decls avdl) with
    | Some { mutability = Constant; _ } -> Error [ConstantAssignError (f,x)]
    | Some { mutability = Immutable; _ } when f <> "constructor" -> Error [ImmutabilityError (f,x)]
    | _ -> Ok ()

let typecheck_local_decls (f : ide) (vdl : local_var_decl list) = List.fold_left
  (fun acc vd -> match vd.ty with 
    | MapT(_) -> acc >> Error [MapInLocalDecl (f,vd.name)]
    | _ -> acc)
  (Ok ())
  vdl

(* ret: the return types of the function f *)
let rec typecheck_cmd ?(ret : base_type list = []) (f : ide) (edl : enum_decl list) (vdl : all_var_decls) = function 
    | Skip -> Ok ()
    | Placeholder -> assert(false) (* should not happen after modifier expansion *)

    | Assign(x,e) -> 
        check_assignable f x vdl
        >>
        (match typecheck_expr f edl vdl e,typecheck_expr f edl vdl (Var x) with
          | Ok(te),Ok(tx) -> if subtype te tx then Ok() else Error [TypeError (f,e,te,tx)]
          | res1,res2 -> typeckeck_result_from_expr_result (res1 >>+ res2))

    | Decons(xl, (LowCall(e_to,e_value,_,e_args) as e)) ->
        (match xl with
          | [_; None] -> Ok ()
          | _ -> Error [LowCallError (f, "the result of a low-level call must be assigned as (bool b, ) = ... or (b, ) = ...")])
        >>
        (* the success flag must be assigned to a mutable bool variable *)
        (match xl with
          | Some x :: _ -> check_assignable f x vdl >> (match typecheck_expr f edl vdl (Var x) with
            | Ok(BoolET) -> Ok ()
            | Ok(tx) -> Error [TypeError (f,e,BoolET,tx)]
            | res -> typeckeck_result_from_expr_result res)
          | _ -> Ok ())
        >>
        (* low-level calls are members of address, not of contract types *)
        (match typecheck_expr f edl vdl e_to with
          | Ok(AddrET _) -> Ok ()
          | Ok(t) -> Error [TypeError (f,e_to,t,AddrET false)]
          | res -> typeckeck_result_from_expr_result res)
        >>
        (match typecheck_expr f edl vdl e_value with
          | Ok(t) when subtype t UintET -> Ok ()
          | Ok(t) -> Error [TypeError (f,e_value,t,UintET)]
          | res -> typeckeck_result_from_expr_result res)
        >>
        List.fold_left (fun acc ea -> acc >> (match typecheck_expr f edl vdl ea with
          | Ok(RatConstET _ as t) -> Error [TypeError (f,ea,t,IntET)]
          | Ok(MapET _) -> Error [LowCallError (f, "mappings cannot be passed as arguments")]
          | Ok _ -> Ok ()
          | res -> typeckeck_result_from_expr_result res)) (Ok ()) e_args

    (* (x1, ..., xn) = e.g(args), where g returns n values *)
    | Decons(xl, (FunCall(_,g,_,_) as e)) ->
        let xs = List.filter_map (fun x -> x) xl in
        (match List.find_opt (fun x -> List.length (List.filter ((=) x) xs) > 1) xs with
          | Some x -> Error [DeconsError (f, "variable " ^ x ^ " is assigned multiple times in " ^ string_of_cmd (Decons(xl,e)))]
          | None -> Ok ())
        >>
        List.fold_left (fun acc x -> acc >> check_assignable f x vdl) (Ok ()) xs
        >>
        (match typecheck_call f edl vdl e with
            | Ok ret' when List.length ret' <> List.length xl ->
                Error [DeconsError (f, "function " ^ g ^ " returns " ^ string_of_int (List.length ret') ^ " values, but " ^ string_of_int (List.length xl) ^ " are expected")]
            | Ok ret' -> List.fold_left2 (fun acc x t -> acc >> (match x with
                | None -> Ok ()
                | Some x -> (match typecheck_expr f edl vdl (Var x) with
                  | Ok(tx) when subtype (exprtype_of_decltype t) tx -> Ok ()
                  | Ok(tx) -> Error [TypeError (f,e,exprtype_of_decltype t,tx)]
                  | res -> typeckeck_result_from_expr_result res))) (Ok ()) xl ret'
            | Error log -> Error log)

    | Decons(xl,e) -> Error [DeconsError (f, "the right-hand side of " ^ string_of_cmd (Decons(xl,e)) ^ " must be a function call")]

    | MapW(x,ek,ev) ->  
        (match typecheck_expr f edl vdl (Var x),
               typecheck_expr f edl vdl ek,
               typecheck_expr f edl vdl ev with
          | Ok(tx),Ok(tk),Ok(tv) -> (match tx with
              | MapET(txk,_) when not (subtype tk txk) -> Error [TypeError (f,ek,tk,txk)] 
              | MapET(_,txv) when not (subtype tv txv) -> Error [TypeError (f,ev,tv,txv)] 
              | MapET(_,_) -> Ok()
              | _ -> Error [NotMapError (f,Var x)])
          | res1,res2,res3 -> typeckeck_result_from_expr_result (res1 >>+ res2 >>+ res3))

    | Seq(c1,c2) -> 
        typecheck_cmd ~ret f edl vdl c1
        >>
        typecheck_cmd ~ret f edl vdl c2

    | If(e,c1,c2) -> (match typecheck_expr f edl vdl e with
          | Ok(BoolConstET true)  -> typecheck_cmd ~ret f edl vdl c1
          | Ok(BoolConstET false) -> typecheck_cmd ~ret f edl vdl c2
          | Ok(BoolET) -> 
              typecheck_cmd ~ret f edl vdl c1
              >>
              typecheck_cmd ~ret f edl vdl c2
          | Ok(te) -> Error [TypeError (f,e,te,BoolET)]
          | res -> typeckeck_result_from_expr_result res)

    | Send(ercv,eamt) -> (match typecheck_expr f edl vdl ercv with
          | Ok(AddrET(true)) -> Ok() (* can only send to payable addresses *)
          | Ok(t_ercv) -> Error [TypeError(f,ercv,t_ercv,AddrET(true))]
          | res -> typeckeck_result_from_expr_result res) 
          >>
          (match typecheck_expr f edl vdl eamt with
          | Ok(t_eamt) when subtype t_eamt UintET -> Ok()
          | Ok(t_eamt) -> Error [TypeError(f,eamt,t_eamt,UintET)]
          | res -> typeckeck_result_from_expr_result res)

    | SelfDestruct(e) -> (match typecheck_expr f edl vdl e with
          | Ok(AddrET(true)) -> Ok() (* the beneficiary must be payable *)
          | Ok(t_e) -> Error [TypeError(f,e,t_e,AddrET(true))]
          | res -> typeckeck_result_from_expr_result res)

    | Req(e) -> (match typecheck_expr f edl vdl e with
          | Ok(BoolET) | Ok(BoolConstET _) -> Ok() 
          | Ok(te) -> Error [TypeError (f,e,te,BoolET)]
          | res -> typeckeck_result_from_expr_result res)

    | Block(lvdl,c) ->
        typecheck_local_decls f lvdl
        >>
        let vdl' = push_local_decls vdl lvdl in
        typecheck_cmd ~ret f edl vdl' c

    | ExecBlock(_) -> assert(false) (* should not happen at static time *)

    | Decl(_) -> assert(false) (* should not happen after blockify *)

    (* a call as a statement: the returned values (if any) are discarded *)
    | ProcCall(e_to,g,e_value,e_args) ->
        typecheck_call f edl vdl (FunCall(e_to,g,e_value,e_args)) |> (function Ok _ -> Ok () | Error log -> Error log)

    | ExecProcCall(_) -> assert(false) (* should not happen at static time *)

    (* return e.g(args), where g returns zero or multiple values *)
    | Return([FunCall(_) as e]) when (match typecheck_call f edl vdl e with Ok ret' -> List.length ret' <> 1 | _ -> false) ->
        (match typecheck_call f edl vdl e with
          | Ok ret' when List.length ret' <> List.length ret -> Error [ReturnArityError (f, List.length ret', List.length ret)]
          | Ok ret' -> List.fold_left2 (fun acc t' t ->
              if subtype (exprtype_of_decltype t') (exprtype_of_decltype t) then acc
              else acc >> Error [TypeError (f,e,exprtype_of_decltype t',exprtype_of_decltype t)]) (Ok ()) ret' ret
          | Error log -> Error log)
    | Return(el) when List.length el <> List.length ret -> Error [ReturnArityError (f, List.length el, List.length ret)]
    | Return(el) -> List.fold_left2 (fun acc e t ->
        let te = exprtype_of_decltype t in
        acc >> (match typecheck_expr f edl vdl e with
          | Ok(t') when subtype t' te -> Ok()
          | Ok(t') -> Error [TypeError (f,e,t',te)]
          | res -> typeckeck_result_from_expr_result res))
        (Ok ()) el ret

let is_local (x : ide) (env : all_var_decls) = 
  List.exists (fun (vd : local_var_decl) -> vd.name = x) env.lvars

let rec mutability_of_expr e (env : all_var_decls) = 
  let m e = mutability_of_expr e env in
  let join_all = List.fold_left (fun acc e -> join_mutability acc (m e)) in
  match e with
  | BoolConst _ 
  | IntConst _
  | IntVal _ 
  | UintVal _
  | AddrConst _ -> Pure
  | BlockNum
  | This -> View
  | Var x -> 
    if x="msg.value" then Payable 
    else if is_local x env then Pure 
    else View
  | MapR(e1,e2) -> join_mutability View (join_mutability (m e1) (m e2))
  | BalanceOf(e) -> join_mutability (m e) View
  | Not(e) -> m e
  | And(e1,e2) 
  | Or(e1,e2)
  | Add(e1,e2)
  | Sub(e1,e2)
  | Mul(e1,e2)
  | Div(e1,e2)
  | Eq(e1,e2)
  | Neq(e1,e2)
  | Leq(e1,e2)
  | Lt(e1,e2)   
  | Geq(e1,e2)
  | Gt(e1,e2) -> join_mutability (m e1) (m e2)
  | IfE(e1,e2,e3) -> join_mutability (m e1) (join_mutability (m e2) (m e3))
  | IntCast(e)
  | UintCast(e) 
  | AddrCast(e) 
  | PayableCast(e) -> m e
  | EnumOpt(_,_) -> Pure 
  | EnumCast(_,e)
  | ContractCast(_,e) -> m e
  | UnknownCast(_) -> assert(false) (* should not happen after preprocessing *)
  | FunCall(e_to,g,e_value,e_args) -> join_all (mutability_of_call env e_to g e_value) ([e_to; e_value] @ e_args)
  | ExecFunCall(_) -> assert(false) (* this should not happen at static time *)
  (* a low-level call may modify the state *)
  | LowCall(e_to,e_value,_,e_args) -> join_all NonPayable ([e_to; e_value] @ e_args)
  | ExecLowCall(_) -> assert(false) (* this should not happen at static time *)
  | TupleVal(_) -> assert(false) (* this should not happen at static time *)

(* the mutability of a call e_to.g{value: e_value}(...) is that of g, except that:
   - calling a payable function does not make the caller payable;
   - sending ETH modifies the state.
   If g cannot be resolved (this is a typechecking error), it is assumed to modify the state *)
and mutability_of_call env e_to g e_value =
  let mg = match typecheck_expr "" [] env e_to with
    | Ok(ContractET c) -> (match Option.bind (funs_of_contract env c) (fun fdl -> find_fun fdl g) with
      | Some (Proc(_,_,_,_,Payable,_)) -> NonPayable
      | Some (Proc(_,_,_,_,mg,_)) -> mg
      | _ -> NonPayable)
    | _ -> NonPayable in
  if e_value <> IntConst Z.zero then join_mutability mg NonPayable else mg

and mutability_of_cmd c (env : all_var_decls) = 
  let me e = mutability_of_expr e env and mc c = mutability_of_cmd c env in
  let join_all = List.fold_left (fun acc e -> join_mutability acc (me e)) in
  match c with
  | Skip | Placeholder -> Pure
  | Assign(x,e) -> join_mutability (if is_local x env then Pure else NonPayable) (me e) 
  | Decons(xl,e) ->
    let m = List.fold_left (fun acc x -> match x with
      | Some x when not (is_local x env) -> NonPayable
      | _ -> acc) Pure xl
    in join_mutability m (me e)
  | MapW(_,ek,ev) -> join_mutability NonPayable (join_mutability (me ek) (me ev)) 
  | Seq(c1,c2) -> join_mutability (mc c1) (mc c2)
  | If(e,c1,c2) -> join_mutability (me e) (join_mutability (mc c1) (mc c2))
  | Send(e1,e2) -> join_mutability NonPayable (join_mutability (me e1) (me e2)) 
  | SelfDestruct(e) -> join_mutability NonPayable (me e)
  | Req(e) -> me e
  | Block(lvdl,c) -> mutability_of_cmd c (push_local_decls env lvdl)
  | ExecBlock(_) -> assert(false) (* should not happen at static time *)
  | Decl(_) -> assert(false) (* should not happen after blockify *)
  | ProcCall(e_to,g,e_value,e_args) -> join_all (mutability_of_call env e_to g e_value) ([e_to; e_value] @ e_args)
  | ExecProcCall(_) -> assert(false) (* should not happen at static time *)
  | Return(el) -> join_all Pure el

let typecheck_constructor_mutability m c (env : all_var_decls) =
  let m_actual = join_mutability NonPayable (mutability_of_cmd c env) in
  if leq_mutability m_actual m then Ok() 
  else Error [FunMutabilityError ("constructor",m,m_actual)]

let typecheck_fun_mutability f m c (env : all_var_decls) =
  let m_actual = mutability_of_cmd c env in
  if leq_mutability m_actual m then Ok() 
  else Error [FunMutabilityError (f,m,m_actual)]

(* receive() must be external and payable, and have no parameters and no return values *)
let typecheck_receive = function
  | Proc ("receive",al,_,v,m,ret) ->
      (if v <> External then Error [ReceiveError "receive function must be external"] else Ok ())
      >>
      (if m <> Payable then Error [ReceiveError "receive function must be payable"] else Ok ())
      >>
      (if al <> [] then Error [ReceiveError "receive function cannot have parameters"] else Ok ())
      >>
      (if ret <> [] then Error [ReceiveError "receive function cannot return values"] else Ok ())
  | _ -> Ok ()

(* fallback() must be external, payable or non-payable, and have no parameters
   and no return values (tinysol does not support fallback(bytes calldata) returns (bytes memory)) *)
let typecheck_fallback = function
  | Proc ("fallback",al,_,v,m,ret) ->
      (if v <> External then Error [FallbackError "fallback function must be external"] else Ok ())
      >>
      (if m <> Payable && m <> NonPayable then Error [FallbackError "fallback function must be payable or non-payable"] else Ok ())
      >>
      (if al <> [] then Error [FallbackError "fallback function cannot have parameters"] else Ok ())
      >>
      (if ret <> [] then Error [FallbackError "fallback function cannot return values"] else Ok ())
  | _ -> Ok ()

(* selfdestruct in the constructor is not supported. In the EVM, since Cancun
   (EIP-6780), a contract that self-destructs in the transaction that creates it
   is deleted, while tinysol never deletes contracts *)
let rec has_selfdestruct = function
  | SelfDestruct _ -> true
  | Seq(c1,c2) | If(_,c1,c2) -> has_selfdestruct c1 || has_selfdestruct c2
  | Block(_,c) -> has_selfdestruct c
  | _ -> false

let typecheck_no_selfdestruct_in_constructor c =
  if has_selfdestruct c
  then Error [CallError ("constructor", "selfdestruct in the constructor is not supported")]
  else Ok ()

(* env: the environment of the contract (without local variables) *)
let typecheck_fun (edl : enum_decl list) (env : all_var_decls) = function
  | Constr (al,c,m) ->
      no_dup_local_var_decls "constructor" al
      >>
      typecheck_no_selfdestruct_in_constructor c
      >>
      typecheck_local_decls "constructor" al
      >> 
      typecheck_cmd "constructor" edl (push_local_decls env al) c
      >>
      typecheck_constructor_mutability m c (push_local_decls env al)
  | Proc (f,al,c,_,m,ret) as fd ->
      typecheck_receive fd
      >>
      typecheck_fallback fd
      >>
      no_dup_local_var_decls f al
      >> 
      typecheck_local_decls f al
      >>
      typecheck_cmd ~ret f edl (push_local_decls env al) c
      >>
      typecheck_fun_mutability f m c (push_local_decls env al)    

(* dup_first: finds the first duplicate in a list *)
let rec dup_first (l : 'a list) : 'a option = match l with 
  | [] -> None
  | h::tl -> if List.mem h tl then Some h else dup_first tl

let typecheck_enums (edl : enum_decl list) = 
  match dup_first (List.map (fun (Enum(x,_)) -> x) edl) with
  | Some x -> Error [EnumDupName x] (* there are two enums with the same name *)
  | None -> List.fold_left (fun acc (Enum(x,ol)) -> 
      match dup_first ol with 
      | Some o -> acc >> (Error [EnumDupOption (x,o)])
      | None -> acc
    )
    (Ok ()) 
    edl

(* typecheck_contract : contract -> (unit,string) result 
    Perform several static checks on a given contract. The result is:
    - Ok () if all checks succeed 
    - Error log otherwise, where log explains the reasons of the failed checks     
 *)

(* As in Solidity:
   - constant state variables must be initialized in their declaration;
   - mappings cannot be constant or immutable. *)
let typecheck_state_var_decls (vdl : var_decl list) : typecheck_result =
  List.fold_left (fun acc (vd : var_decl) -> acc >> (match vd with
    | { ty = MapT _; mutability = Constant; _ } -> Error [StateVarDeclError (vd.name, "mappings cannot be constant")]
    | { ty = MapT _; mutability = Immutable; _ } -> Error [StateVarDeclError (vd.name, "mappings cannot be immutable")]
    | { mutability = Constant; init_value = None; _ } -> Error [StateVarDeclError (vd.name, "constant variables must be initialized")]
    (* the initializer must have the declared type *)
    | { ty = MapT _; init_value = Some _; _ } -> Error [StateVarDeclError (vd.name, "mappings cannot be initialized")]
    | { ty = VarT t; init_value = Some v; _ } ->
        let tv = match v with
          | Int n | Uint n -> IntConstET n
          | Bool b -> BoolConstET b
          | Addr _ -> AddrET false
          | Map _ -> assert(false) in
        let t' = exprtype_of_decltype t in
        if subtype tv t' then Ok () 
        else Error [StateVarDeclError (vd.name, "initializer of type " ^ string_of_exprtype tv ^ " is not convertible to " ^ string_of_exprtype t')]
    | _ -> Ok ()))
  (Ok ()) vdl

(* others: the other contracts (e.g., those in the same file), which are used
   to typecheck the calls to their functions. A call to a function of a contract
   that is neither the current one nor in others is a typechecking error *)
let typecheck_contract ?(others : contract list = []) (Contract(c,edl,vdl,fdl)) : typecheck_result =
  let env = { svars = vdl; lvars = []; cname = c; funs = fdl; 
              contracts = List.filter (fun (Contract(c',_,_,_)) -> c' <> c) others } in
  (* no multiply declared enums *)
  typecheck_enums edl 
  >>
  (* constants are initialized; mappings are mutable *)
  typecheck_state_var_decls vdl
  >>
  (* no multiply declared state variables *)
  no_dup_var_decls vdl
  >>
  (* no multiply declared functions *)
  no_dup_fun_decls fdl
  >>
  List.fold_left (fun acc fd -> acc >> typecheck_fun edl env fd) (Ok ()) fdl  


let string_of_typecheck_result = function
  Ok() -> "Typecheck ok"
| Error log -> List.fold_left 
  (fun acc ex -> acc ^ (if acc="" then "" else "\n") ^ string_of_typecheck_error ex) "" log