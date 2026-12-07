(******************************************************************************)
(*                              Function modifiers                            *)
(******************************************************************************)

(* Modifiers are expanded at parse time: the rest of tinysol (typechecker,
   interpreter) only sees ordinary functions.

   A function  f(..) m1(a1) ... mn(an) { body }  becomes the body of m1, where
   the placeholder _ is replaced by the body of m2, and so on, until the body
   of mn, whose placeholder is replaced by { body }.
   The parameters of each modifier become local variables, initialized with the
   actual arguments: as in Solidity, the arguments of mi are evaluated when mi
   is entered (i.e., after the code of m1..m(i-1) that precedes their _).

   To avoid captures, the parameters and the local variables of the modifier
   are renamed with fresh names (containing $, so they cannot clash with
   user-defined identifiers), and the body of the function is put in a block.

   Inlining coincides with the Solidity semantics, except in two cases, which
   are rejected:
   - in Solidity, return in the code that replaces _ only exits that code, and
     the modifier code after _ is still executed: inlining would skip it.
     Hence, if a modifier has code after _ (i.e., _ is not in tail position),
     the code that replaces _ cannot contain return;
   - the modifier body cannot use a variable that is shadowed by a parameter
     of the function (after inlining, it would refer to the parameter). *)

open Ast

type modifier_decl = {
  mname : ide;
  mparams : local_var_decl list;
  mbody : cmd;
}

(* modifier invocation m(args) in a function header *)
type modifier_inv = ide * expr list

(* attributes in a function header *)
type fun_attr =
  | AVis of visibility_t
  | AMut of fun_mutability_t
  | AMod of modifier_inv

(* members of a contract, in any order *)
type contract_member =
  | MEnum of enum_decl
  | MVar of var_decl
  | MMod of modifier_decl
  | MFun of fun_decl * modifier_inv list

exception ModifierError of string

let error fmt = Printf.ksprintf (fun s -> raise (ModifierError s)) fmt

let () = Printexc.register_printer (function
  | ModifierError s -> Some ("modifier error: " ^ s)
  | _ -> None)

(* splits the attributes of a function header into visibility, mutability and modifiers *)
let split_attrs (f : ide) (al : fun_attr list) =
  let vis = List.filter_map (function AVis v -> Some v | _ -> None) al in
  let mut = List.filter_map (function AMut m -> Some m | _ -> None) al in
  let mods = List.filter_map (function AMod m -> Some m | _ -> None) al in
  let mut = match mut with
    | [] -> NonPayable
    | [m] -> m
    | _ -> error "function %s: multiple mutability specifiers" f in
  let vis = match vis with
    | [] -> None
    | [v] -> Some v
    | _ -> error "function %s: multiple visibility specifiers" f in
  (vis, mut, mods)

(******************************************************************************)
(*                                 Utilities                                  *)
(******************************************************************************)

let rec map_vars_expr (r : ide -> ide) (e : expr) : expr =
  let m = map_vars_expr r in
  match e with
  | Var x -> Var (r x)
  | BoolConst _ | IntConst _ | IntVal _ | UintVal _ | AddrConst _ | BlockNum | This | EnumOpt _ -> e
  | MapR(e1,e2) -> MapR(m e1, m e2)
  | BalanceOf e1 -> BalanceOf (m e1)
  | Not e1 -> Not (m e1)
  | And(e1,e2) -> And(m e1, m e2)
  | Or(e1,e2) -> Or(m e1, m e2)
  | Add(e1,e2) -> Add(m e1, m e2)
  | Sub(e1,e2) -> Sub(m e1, m e2)
  | Mul(e1,e2) -> Mul(m e1, m e2)
  | Div(e1,e2) -> Div(m e1, m e2)
  | Eq(e1,e2) -> Eq(m e1, m e2)
  | Neq(e1,e2) -> Neq(m e1, m e2)
  | Leq(e1,e2) -> Leq(m e1, m e2)
  | Lt(e1,e2) -> Lt(m e1, m e2)
  | Geq(e1,e2) -> Geq(m e1, m e2)
  | Gt(e1,e2) -> Gt(m e1, m e2)
  | IfE(e1,e2,e3) -> IfE(m e1, m e2, m e3)
  | IntCast e1 -> IntCast (m e1)
  | UintCast e1 -> UintCast (m e1)
  | AddrCast e1 -> AddrCast (m e1)
  | PayableCast e1 -> PayableCast (m e1)
  | UnknownCast(x,e1) -> UnknownCast(x, m e1)
  | EnumCast(x,e1) -> EnumCast(x, m e1)
  | ContractCast(x,e1) -> ContractCast(x, m e1)
  | FunCall(e1,f,e2,el) -> FunCall(m e1, f, m e2, List.map m el)
  | ExecFunCall c -> ExecFunCall (map_vars_cmd r c)
  | LowCall(e1,e2,s,el) -> LowCall(m e1, m e2, s, List.map m el)
  | ExecLowCall c -> ExecLowCall (map_vars_cmd r c)
  | TupleVal el -> TupleVal (List.map m el)

and map_vars_cmd (r : ide -> ide) (c : cmd) : cmd =
  let me = map_vars_expr r and mc = map_vars_cmd r in
  let rd (vd : local_var_decl) = { vd with name = r vd.name } in
  match c with
  | Skip | Placeholder -> c
  | Assign(x,e) -> Assign(r x, me e)
  | Decons(xl,e) -> Decons(List.map (Option.map r) xl, me e)
  | MapW(x,e1,e2) -> MapW(r x, me e1, me e2)
  | Seq(c1,c2) -> Seq(mc c1, mc c2)
  | If(e,c1,c2) -> If(me e, mc c1, mc c2)
  | Send(e1,e2) -> Send(me e1, me e2)
  | SelfDestruct(e) -> SelfDestruct(me e)
  | Req e -> Req (me e)
  | Block(vdl,c1) -> Block(List.map rd vdl, mc c1)
  | ExecBlock c1 -> ExecBlock (mc c1)
  | Decl vd -> Decl (rd vd)
  | ProcCall(e1,f,e2,el) -> ProcCall(me e1, f, me e2, List.map me el)
  | ExecProcCall c1 -> ExecProcCall (mc c1)
  | Return el -> Return (List.map me el)

(* variables used in e (computed through map_vars_expr) *)
let vars_of_cmd (c : cmd) : ide list =
  let acc = ref [] in
  ignore (map_vars_cmd (fun x -> acc := x :: !acc; x) c);
  !acc

let rec declared_vars (c : cmd) : ide list = match c with
  | Decl vd -> [vd.name]
  | Block(vdl,c1) -> List.map (fun (vd : local_var_decl) -> vd.name) vdl @ declared_vars c1
  | Seq(c1,c2) | If(_,c1,c2) -> declared_vars c1 @ declared_vars c2
  | _ -> []

let rec has_placeholder (c : cmd) : bool = match c with
  | Placeholder -> true
  | Seq(c1,c2) | If(_,c1,c2) -> has_placeholder c1 || has_placeholder c2
  | Block(_,c1) -> has_placeholder c1
  | _ -> false

(* no code can be executed after a placeholder *)
let rec placeholder_in_tail (c : cmd) : bool = match c with
  | Seq(c1,c2) -> not (has_placeholder c1) && placeholder_in_tail c2
  | If(_,c1,c2) -> placeholder_in_tail c1 && placeholder_in_tail c2
  | Block(_,c1) -> placeholder_in_tail c1
  | _ -> true

let rec has_return (c : cmd) : bool = match c with
  | Return _ -> true
  | Seq(c1,c2) | If(_,c1,c2) -> has_return c1 || has_return c2
  | Block(_,c1) -> has_return c1
  | _ -> false

let rec subst_placeholder (inner : cmd) (c : cmd) : cmd = match c with
  | Placeholder -> inner
  | Seq(c1,c2) -> Seq(subst_placeholder inner c1, subst_placeholder inner c2)
  | If(e,c1,c2) -> If(e, subst_placeholder inner c1, subst_placeholder inner c2)
  | Block(vdl,c1) -> Block(vdl, subst_placeholder inner c1)
  | _ -> c

(******************************************************************************)
(*                                 Expansion                                  *)
(******************************************************************************)

(* expands the i-th modifier invocation m(args) of function f, where inner is
   the code that replaces the placeholder *)
let expand_inv (mdl : modifier_decl list) (f : ide) (fparams : ide list) (i : int) ((m, args) : modifier_inv) (inner : cmd) : cmd =
  let md = match List.find_opt (fun md -> md.mname = m) mdl with
    | Some md -> md
    | None -> error "function %s: modifier %s is not declared" f m in
  if List.length args <> List.length md.mparams then
    error "function %s: modifier %s expects %d arguments, but %d are given" f m (List.length md.mparams) (List.length args);
  if not (placeholder_in_tail md.mbody) && has_return inner then
    error "function %s: return is not supported in the code that replaces _ in modifier %s, which has code after _" f m;
  let locals = List.map (fun (vd : local_var_decl) -> vd.name) md.mparams @ declared_vars md.mbody in
  (match List.find_opt (fun x -> List.mem x fparams && not (List.mem x locals)) (vars_of_cmd md.mbody) with
   | Some x -> error "function %s: parameter %s shadows the variable %s used in modifier %s" f x x m
   | None -> ());
  let fresh x = if List.mem x locals then Printf.sprintf "%s$%d$%s" m i x else x in
  let body = subst_placeholder inner (map_vars_cmd fresh md.mbody) in
  match md.mparams with
  | [] -> body
  | pl ->
    (* { T1 p1; p1 = a1; ...; body } *)
    let init = List.fold_right2 (fun (vd : local_var_decl) a acc ->
        let x = fresh vd.name in Seq(Decl { vd with name = x }, Seq(Assign(x, a), acc)))
        pl args body in
    Block([], init)

let expand_fun (mdl : modifier_decl list) ((fd, invs) : fun_decl * modifier_inv list) : fun_decl =
  let name, params, body = match fd with
    | Constr(al,c,_) -> "constructor", al, c
    | Proc(f,al,c,_,_,_) -> f, al, c in
  if has_placeholder body then error "function %s: _ can only be used in modifiers" name;
  let fparams = List.map (fun (vd : local_var_decl) -> vd.name) params in
  let body' =
    if invs = [] then body
    else snd (List.fold_right (fun inv (i, inner) -> (i-1, expand_inv mdl name fparams i inv inner))
                invs (List.length invs - 1, Block([], body))) in
  match fd with
  | Constr(al,_,m) -> Constr(al, body', m)
  | Proc(f,al,_,v,m,ret) -> Proc(f, al, body', v, m, ret)

(* builds a contract from its members, expanding modifiers *)
let make_contract (c : ide) (ml : contract_member list) : contract =
  let edl = List.filter_map (function MEnum e -> Some e | _ -> None) ml in
  let vdl = List.filter_map (function MVar v -> Some v | _ -> None) ml in
  let mdl = List.filter_map (function MMod m -> Some m | _ -> None) ml in
  let fdl = List.filter_map (function MFun (f,i) -> Some (f,i) | _ -> None) ml in
  let rec dup = function [] -> None | x :: l -> if List.mem x l then Some x else dup l in
  (match dup (List.map (fun md -> md.mname) mdl) with
   | Some m -> error "modifier %s is declared multiple times" m
   | None -> ());
  Contract(c, edl, vdl, List.map (expand_fun mdl) fdl)
