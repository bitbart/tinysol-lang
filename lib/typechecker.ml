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
  | IntConstET of int
  | RatConstET of Q.t     (* literal whose value is not an integer (or exceeds the range of IntConstET) *)
  | IntET
  | UintET
  | AddrET of bool
  | EnumET of ide
  | ContractET of ide
  | MapET of exprtype * exprtype

let rec string_of_exprtype = function
  | BoolConstET b   -> "bool " ^ (if b then "true" else "false")
  | BoolET          -> "bool"
  | IntConstET n    -> "int " ^ string_of_int n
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
| ReturnArityError (f,n,m) -> logfun f "returning " ^ string_of_int n ^ " values, but " ^ string_of_int m ^ " are declared"
| DivisionByZero (f,e) -> logfun f "division by zero in expression " ^ (string_of_expr e)
| ex -> Printexc.to_string ex

let exprtype_of_decltype = function
  | IntBT         -> IntET
  | UintBT        -> UintET
  | BoolBT        -> BoolET
  | AddrBT(b)     -> AddrET(b)
  | EnumBT _      -> UintET
  | ContractBT x  -> ContractET x 
  | UnknownBT _   -> assert(false) (* should not happen after preprocessing *)

(* typechecker functions take as input the list of variable declarations:
  - var_decl:       state variables 
  - local_var_decl: local variables
  The type all_var_decls encapsulates the list of these variables.
*)

type all_var_decls = (var_decl list) * (local_var_decl list)

let get_state_var_decls (avdl : all_var_decls) : var_decl list = fst avdl 
let get_local_var_decls (avdl : all_var_decls) : local_var_decl list = snd avdl 

(* merges a list of state variable decls and a list of local variable decls *)
let merge_var_decls (vdl : var_decl list) (lvdl : local_var_decl list) : all_var_decls = vdl , lvdl  

(* adds a list of local variables to all_var_decls *)
let push_local_decls ((vdl: var_decl list),(old_lvdl : local_var_decl list)) new_lvdl = 
  (vdl , new_lvdl @ old_lvdl)  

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
  | UintET -> (match t0 with IntConstET n when n>=0 -> true | UintET -> true | _ -> false)
  | IntET -> (match t0 with IntConstET _ | IntET -> true | _ -> false) (* uint is not convertible to int *)
  | AddrET _ -> (match t0 with AddrET _ -> true | _ -> false)
  | _ -> t0 = t1

(* Literals have arbitrary precision: arithmetic between literal types is
   exact, over the rationals. A literal type is IntConstET when its value is
   an integer, and RatConstET otherwise. Since RatConstET is a subtype of no
   other type, a non-integer literal can only be combined with other literals. *)

let const_q = function
  | IntConstET n -> Some (Q.of_int n)
  | RatConstET q -> Some q
  | _ -> None

let exprtype_of_q (q : Q.t) : exprtype =
  if Z.equal (Q.den q) Z.one && Z.fits_int (Q.num q) then IntConstET (Z.to_int (Q.num q))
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

  | This -> Ok(AddrET false) (* TODO: check coherence with Solidity *)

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
     | Ok(BoolConstET false),Ok(t2) when subtype t2 BoolET -> Ok(BoolConstET false)
     | Ok(t1),Ok(BoolConstET false) when subtype t1 BoolET -> Ok(BoolConstET false)
     | Ok(t1),Ok(t2) when subtype t1 BoolET && subtype t2 BoolET -> Ok(BoolET)
     | Ok(t1),_ when not (subtype t1 BoolET) -> Error [TypeError (f,e1,t1,BoolET)]
     | _,Ok(t) -> Error [TypeError (f,e2,t,BoolET)]
     | err1,err2 -> err1 >>+ err2)

  | Or(e1,e2) ->
    (match (typecheck_expr f edl vdl e1,typecheck_expr f edl vdl e2) with
     | Ok(BoolConstET true),Ok(t2) when subtype t2 BoolET -> Ok(BoolConstET true)
     | Ok(t1),Ok(BoolConstET true) when subtype t1 BoolET -> Ok(BoolConstET true)
     | Ok(t1),Ok(t2) when subtype t1 BoolET && subtype t2 BoolET -> Ok(BoolET)
     | Ok(t1),_ when not (subtype t1 BoolET) -> Error [TypeError (f,e1,t1,BoolET)]
     | _,Ok(t2) -> Error [TypeError (f,e2,t2,BoolET)]
     | err1,err2 -> err1 >>+ err2)

  | Add(e1,e2) ->
    (match (typecheck_expr f edl vdl e1,typecheck_expr f edl vdl e2) with
     | Ok(t1),Ok(t2) when const_q t1 <> None && const_q t2 <> None ->
        Ok(exprtype_of_q (Q.add (Option.get (const_q t1)) (Option.get (const_q t2))))
     | Ok(t1),Ok(t2) when subtype t1 UintET && subtype t2 UintET -> Ok(UintET)
     | Ok(t1),Ok(t2) when subtype t1 IntET && subtype t2 IntET -> Ok(IntET)
     | Ok(t1),_ when not (subtype t1 IntET) -> Error [TypeError (f,e1,t1,IntET)]
     | _,Ok(t2) -> Error [TypeError (f,e2,t2,IntET)]
     | err1,err2 -> err1 >>+ err2)

  | Sub(e1,e2) ->
    (match (typecheck_expr f edl vdl e1,typecheck_expr f edl vdl e2) with
     | Ok(t1),Ok(t2) when const_q t1 <> None && const_q t2 <> None ->
        Ok(exprtype_of_q (Q.sub (Option.get (const_q t1)) (Option.get (const_q t2))))
     | Ok(t1),Ok(t2) when subtype t1 UintET && subtype t2 UintET -> Ok(UintET)
     | Ok(t1),Ok(t2) when subtype t1 IntET && subtype t2 IntET -> Ok(IntET)
     | Ok(t1),_ when not (subtype t1 IntET) -> Error [TypeError (f,e1,t1,IntET)]
     | _,Ok(t2) -> Error [TypeError (f,e2,t2,IntET)]
     | err1,err2 -> err1 >>+ err2)

  | Mul(e1,e2) ->
    (match (typecheck_expr f edl vdl e1,typecheck_expr f edl vdl e2) with
     | Ok(t1),Ok(t2) when const_q t1 <> None && const_q t2 <> None ->
        Ok(exprtype_of_q (Q.mul (Option.get (const_q t1)) (Option.get (const_q t2))))
     | Ok(t1),Ok(t2) when subtype t1 UintET && subtype t2 UintET -> Ok(UintET)
     | Ok(t1),Ok(t2) when subtype t1 IntET && subtype t2 IntET -> Ok(IntET)
     | Ok(t1),_ when not (subtype t1 IntET) -> Error [TypeError (f,e1,t1,IntET)]
     | _,Ok(t2) -> Error [TypeError (f,e2,t2,IntET)]
     | err1,err2 -> err1 >>+ err2)

  | Div(e1,e2) ->
    (match (typecheck_expr f edl vdl e1,typecheck_expr f edl vdl e2) with
     | Ok(_),Ok(t2) when const_q t2 = Some Q.zero -> Error [DivisionByZero (f,Div(e1,e2))]
     | Ok(t1),Ok(t2) when const_q t1 <> None && const_q t2 <> None ->
        Ok(exprtype_of_q (Q.div (Option.get (const_q t1)) (Option.get (const_q t2))))
     | Ok(t1),Ok(t2) when subtype t1 UintET && subtype t2 UintET -> Ok(UintET)
     | Ok(t1),Ok(t2) when subtype t1 IntET && subtype t2 IntET -> Ok(IntET)
     | Ok(t1),_ when not (subtype t1 IntET) -> Error [TypeError (f,e1,t1,IntET)]
     | _,Ok(t2) -> Error [TypeError (f,e2,t2,IntET)]
     | err1,err2 -> err1 >>+ err2)

  | Eq(e1,e2) ->
    (match (typecheck_expr f edl vdl e1,typecheck_expr f edl vdl e2) with
     | Ok(t1),Ok(t2) when const_cmp (=) t1 t2 <> None -> Ok(Option.get (const_cmp (=) t1 t2))
     | Ok(t1),Ok(t2) when is_rat t1 || is_rat t2 -> Error [TypeError (f,e2,t2,t1)]
     | Ok(t1),Ok(t2) when t1=t2-> Ok(BoolET)
     | Ok(t1),Ok(t2) when subtype t1 UintET && subtype t2 UintET -> Ok(BoolET)
     | Ok(t1),Ok(t2) when subtype t1 IntET && subtype t2 IntET -> Ok(BoolET)
     | Ok(t1),Ok(t2) when subtype t1 t2 && subtype t2 t1 -> Ok(BoolET) (* AddrET _ *)
     | Ok(t1),Ok(t2) -> Error [TypeError (f,e2,t2,t1)]
     | err1,err2 -> err1 >>+ err2)

  | Neq(e1,e2) ->
    (match (typecheck_expr f edl vdl e1,typecheck_expr f edl vdl e2) with
     | Ok(t1),Ok(t2) when const_cmp (<>) t1 t2 <> None -> Ok(Option.get (const_cmp (<>) t1 t2))
     | Ok(t1),Ok(t2) when is_rat t1 || is_rat t2 -> Error [TypeError (f,e2,t2,t1)]
     | Ok(t1),Ok(t2) when t1=t2-> Ok(BoolET)
     | Ok(t1),Ok(t2) when subtype t1 UintET && subtype t2 UintET -> Ok(BoolET)
     | Ok(t1),Ok(t2) when subtype t1 IntET && subtype t2 IntET -> Ok(BoolET)
     | Ok(t1),Ok(t2) when subtype t1 t2 && subtype t2 t1 -> Ok(BoolET) (* AddrET _ *)
     | Ok(t1),Ok(t2) -> Error [TypeError (f,e2,t2,t1)]
     | err1,err2 -> err1 >>+ err2)

  | Leq(e1,e2) ->
    (match (typecheck_expr f edl vdl e1,typecheck_expr f edl vdl e2) with
     | Ok(t1),Ok(t2) when const_cmp (<=) t1 t2 <> None -> Ok(Option.get (const_cmp (<=) t1 t2))
     | Ok(t1),Ok(t2) when is_rat t1 || is_rat t2 -> Error [TypeError (f,e2,t2,t1)]
     | Ok(t1),Ok(t2) when subtype t1 UintET && subtype t2 UintET -> Ok(BoolET)
     | Ok(t1),Ok(t2) when subtype t1 IntET && subtype t2 IntET -> Ok(BoolET)
     | Ok(t1),Ok(IntET) -> Error [TypeError (f,e1,t1,IntET)]
     | (_,Ok(t2)) -> Error [TypeError (f,e2,t2,IntET)]
     | err1,err2 -> err1 >>+ err2)

  | Lt(e1,e2) ->
    (match (typecheck_expr f edl vdl e1,typecheck_expr f edl vdl e2) with
     | Ok(t1),Ok(t2) when const_cmp (<) t1 t2 <> None -> Ok(Option.get (const_cmp (<) t1 t2))
     | Ok(t1),Ok(t2) when is_rat t1 || is_rat t2 -> Error [TypeError (f,e2,t2,t1)]
     | Ok(t1),Ok(t2) when subtype t1 UintET && subtype t2 UintET -> Ok(BoolET)
     | Ok(t1),Ok(t2) when subtype t1 IntET && subtype t2 IntET -> Ok(BoolET)
     | Ok(t1),Ok(IntET) -> Error [TypeError (f,e1,t1,IntET)]
     | (_,Ok(t2)) -> Error [TypeError (f,e2,t2,IntET)]
     | err1,err2 -> err1 >>+ err2)
    
  | Geq(e1,e2) ->
    (match (typecheck_expr f edl vdl e1,typecheck_expr f edl vdl e2) with
     | Ok(t1),Ok(t2) when const_cmp (>=) t1 t2 <> None -> Ok(Option.get (const_cmp (>=) t1 t2))
     | Ok(t1),Ok(t2) when is_rat t1 || is_rat t2 -> Error [TypeError (f,e2,t2,t1)]
     | Ok(t1),Ok(t2) when subtype t1 UintET && subtype t2 UintET -> Ok(BoolET)
     | Ok(t1),Ok(t2) when subtype t1 IntET && subtype t2 IntET -> Ok(BoolET)
     | Ok(t1),Ok(IntET) -> Error [TypeError (f,e1,t1,IntET)]
     | (_,Ok(t2)) -> Error [TypeError (f,e2,t2,IntET)]
     | err1,err2 -> err1 >>+ err2)

  | Gt(e1,e2) ->
    (match (typecheck_expr f edl vdl e1,typecheck_expr f edl vdl e2) with
     | Ok(t1),Ok(t2) when const_cmp (>) t1 t2 <> None -> Ok(Option.get (const_cmp (>) t1 t2))
     | Ok(t1),Ok(t2) when is_rat t1 || is_rat t2 -> Error [TypeError (f,e2,t2,t1)]
     | Ok(t1),Ok(t2) when subtype t1 UintET && subtype t2 UintET -> Ok(BoolET)
     | Ok(t1),Ok(t2) when subtype t1 IntET && subtype t2 IntET -> Ok(BoolET)
     | Ok(t1),Ok(IntET) -> Error [TypeError (f,e1,t1,IntET)]
     | (_,Ok(t2)) -> Error [TypeError (f,e2,t2,IntET)]
     | err1,err2 -> err1 >>+ err2)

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
      | Ok(IntConstET _) | Ok(IntET) | Ok(UintET) -> Ok(IntET)
      | Ok(t) -> Error [TypeError (f,e,t,IntET)]
      | err -> err)

  | UintCast(e) -> (match typecheck_expr f edl vdl e with
      | Ok(IntConstET n) when n>=0 -> Ok(IntConstET n) 
      | Ok(IntET) | Ok(UintET) -> Ok(UintET)
      | Ok(t) -> Error [TypeError (f,e,t,IntET)]
      | err -> err)

  | AddrCast(e) -> (match typecheck_expr f edl vdl e with
      | Ok(AddrET(b))     -> Ok(AddrET b)
      | Ok(IntConstET _)  -> Ok(AddrET false) 
      | Ok(UintET)        -> Ok(AddrET false)
      | Ok(IntET)         -> Ok(AddrET false)
      | Ok(t)             -> Error [TypeError (f,e,t,IntET)] 
      | err               -> err)

  | PayableCast(e) -> (match typecheck_expr f edl vdl e with
      | Ok(AddrET _)      -> Ok(AddrET true)
      | Ok(IntConstET 0)  -> Ok(AddrET false)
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
          | Some i -> Ok(IntConstET i)))

  | EnumCast(x,e) -> (match typecheck_expr f edl vdl e with
      | Ok(IntConstET _) | Ok(UintET) | Ok(IntET) -> Ok(EnumET x)
      | Ok(t) -> Error [TypeError (f,e,t,IntET)]
      | err -> err)

  | ContractCast(x,e) -> (match typecheck_expr f edl vdl e with
      | Ok(AddrET _) -> Ok(ContractET x)
      | Ok(t) -> Error [TypeError (f,e,t,AddrET(false))]
      | err -> err)

  | UnknownCast(_) -> assert(false) (* should not happen after preprocessing *)
  | FunCall(_) -> failwith ("TODO: FunCall")

  | ExecFunCall(_) -> assert(false) (* this should not happen at static time *)

  (* a low-level call returns (bool, bytes): it can only occur in (b, ) = e; *)
  | LowCall(_) -> Error [LowCallError (f, "the result of a low-level call must be assigned as (bool b, ) = ... or (b, ) = ...")]

  | ExecLowCall(_) -> assert(false) (* this should not happen at static time *)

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

    | Decons(_) -> failwith "TODO: multiple return values"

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

    | Req(e) -> (match typecheck_expr f edl vdl e with
          | Ok(BoolET) -> Ok() 
          | Ok(te) -> Error [TypeError (f,e,te,BoolET)]
          | res -> typeckeck_result_from_expr_result res)

    | Block(lvdl,c) ->
        typecheck_local_decls f lvdl
        >>
        let vdl' = push_local_decls vdl lvdl in
        typecheck_cmd ~ret f edl vdl' c

    | ExecBlock(_) -> assert(false) (* should not happen at static time *)

    | Decl(_) -> assert(false) (* should not happen after blockify *)

    | ProcCall(_) -> Ok() (* TODO: ProcCall *)

    | ExecProcCall(_) -> assert(false) (* should not happen at static time *)

    | Return(el) when List.length el <> List.length ret -> Error [ReturnArityError (f, List.length el, List.length ret)]
    | Return(el) -> List.fold_left2 (fun acc e t ->
        let te = exprtype_of_decltype t in
        acc >> (match typecheck_expr f edl vdl e with
          | Ok(t') when subtype t' te -> Ok()
          | Ok(t') -> Error [TypeError (f,e,t',te)]
          | res -> typeckeck_result_from_expr_result res))
        (Ok ()) el ret

let rec mutability_of_expr e (vdl : local_var_decl list) (fdl : fun_decl list) = match e with
  | BoolConst _ 
  | IntConst _
  | IntVal _ 
  | UintVal _
  | AddrConst _ -> Pure
  | BlockNum
  | This -> View
  | Var x -> 
    if x="msg.value" then Payable 
    else if List.mem x (List.map (fun (vd : local_var_decl) -> vd.name) vdl) then Pure 
    else View
  | MapR(e1,e2) -> join_mutability View (join_mutability (mutability_of_expr e1 vdl fdl) (mutability_of_expr e2 vdl fdl))
  | BalanceOf(e) -> join_mutability (mutability_of_expr e vdl fdl) View
  | Not(e) -> mutability_of_expr e vdl fdl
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
  | Gt(e1,e2) -> join_mutability (mutability_of_expr e1 vdl fdl) (mutability_of_expr e2 vdl fdl)
  | IfE(e1,e2,e3) -> join_mutability 
                      (mutability_of_expr e1 vdl fdl) 
                      (join_mutability (mutability_of_expr e2 vdl fdl) (mutability_of_expr e3 vdl fdl))
  | IntCast(e)
  | UintCast(e) 
  | AddrCast(e) 
  | PayableCast(e) -> mutability_of_expr e vdl fdl
  | EnumOpt(_,_) -> Pure 
  | EnumCast(_,e)
  | ContractCast(_,e) -> mutability_of_expr e vdl fdl
  | UnknownCast(_) -> assert(false) (* should not happen after preprocessing *)
  | FunCall(e_to,f,e_value,e_args) ->
      join_mutability
        (Option.get (mutability_of_fun f fdl)) 
        (List.fold_left (fun acc e -> join_mutability acc (mutability_of_expr e vdl fdl)) Pure 
        ([e_to; e_value] @ e_args))
        
  | ExecFunCall(_) -> assert(false) (* this should not happen at static time *)

  (* a low-level call may modify the state *)
  | LowCall(e_to,e_value,_,e_args) ->
      List.fold_left (fun acc e -> join_mutability acc (mutability_of_expr e vdl fdl)) NonPayable 
        ([e_to; e_value] @ e_args)

  | ExecLowCall(_) -> assert(false) (* this should not happen at static time *)

and mutability_of_cmd c (vdl : local_var_decl list) (fdl : fun_decl list) = match c with
  | Skip | Placeholder -> Pure
  | Assign(x,e) -> 
    let m = 
      if List.mem x (List.map (fun (vd : local_var_decl) -> vd.name) vdl) then Pure 
      else NonPayable 
    in join_mutability m (mutability_of_expr e vdl fdl) 
  | Decons(xl,e) ->
    let m = List.fold_left (fun acc x -> match x with
      | Some x when not (List.mem x (List.map (fun (vd : local_var_decl) -> vd.name) vdl)) -> NonPayable
      | _ -> acc) Pure xl
    in join_mutability m (mutability_of_expr e vdl fdl)
  | MapW(_,ek,ev) -> join_mutability NonPayable (join_mutability (mutability_of_expr ek vdl fdl) (mutability_of_expr ev vdl fdl)) 
  | Seq(c1,c2) -> join_mutability (mutability_of_cmd c1 vdl fdl) (mutability_of_cmd c2 vdl fdl)
  | If(e,c1,c2) -> join_mutability 
                    (mutability_of_expr e vdl fdl) 
                    (join_mutability (mutability_of_cmd c1 vdl fdl) (mutability_of_cmd c2 vdl fdl))
  | Send(e1,e2) ->
      join_mutability NonPayable 
        (join_mutability (mutability_of_expr e1 vdl fdl) (mutability_of_expr e2 vdl fdl)) 
  | Req(e) -> mutability_of_expr e vdl fdl
  | Block(lvdl,c) -> mutability_of_cmd c (lvdl @ vdl) fdl
  | ExecBlock(_) -> assert(false) (* should not happen at static time *)
  | Decl(_) -> assert(false) (* should not happen after blockify *)
  | ProcCall(e_to,f,e_value,e_args) -> (match mutability_of_fun f fdl with
      | None -> assert (false) (* should not happen: undeclared functions already checked *)
      | Some m -> join_mutability
        m 
        (List.fold_left (fun acc e -> join_mutability acc (mutability_of_expr e vdl fdl)) Pure 
        ([e_to; e_value] @ e_args)))
  | ExecProcCall(_) -> assert(false) (* should not happen at static time *)
  | Return(el) -> List.fold_left (fun acc e -> join_mutability acc (mutability_of_expr e vdl fdl)) Pure el

and mutability_of_fun (f : ide) (fdl : fun_decl list) : fun_mutability_t option =
  List.fold_left
    (fun acc fd -> match fd with
      | Constr(_,_,m) when f = "constructor" -> Some m
      | Proc(name,_,_,_, m,_) when f = name -> Some m
      | _ -> acc)
  None fdl

let typecheck_constructor_mutability m c (vdl : local_var_decl list) (fdl : fun_decl list)=
  let m_actual = join_mutability NonPayable (mutability_of_cmd c vdl fdl) in
  if leq_mutability m_actual m then Ok() 
  else Error [FunMutabilityError ("constructor",m,m_actual)]

let typecheck_fun_mutability f m c (vdl : local_var_decl list) (fdl : fun_decl list) =
  let m_actual = mutability_of_cmd c vdl fdl in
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

let typecheck_fun (edl : enum_decl list) (vdl : var_decl list) (fdl : fun_decl list) = function
  | Constr (al,c,m) ->
      no_dup_local_var_decls "constructor" al
      >>
      typecheck_local_decls "constructor" al
      >> 
      typecheck_cmd "constructor" edl (merge_var_decls vdl al) c
      >>
      typecheck_constructor_mutability m c al fdl
  | Proc (f,al,c,_,m,ret) as fd ->
      typecheck_receive fd
      >>
      typecheck_fallback fd
      >>
      no_dup_local_var_decls f al
      >> 
      typecheck_local_decls f al
      >>
      typecheck_cmd ~ret f edl (merge_var_decls vdl al) c
      >>
      typecheck_fun_mutability f m c al fdl    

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
    | _ -> Ok ()))
  (Ok ()) vdl

let typecheck_contract (Contract(_,edl,vdl,fdl)) : typecheck_result =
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
  List.fold_left (fun acc fd -> acc >> typecheck_fun edl vdl fdl fd) (Ok ()) fdl  


let string_of_typecheck_result = function
  Ok() -> "Typecheck ok"
| Error log -> List.fold_left 
  (fun acc ex -> acc ^ (if acc="" then "" else "\n") ^ string_of_typecheck_error ex) "" log