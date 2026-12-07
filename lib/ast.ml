(******************************************************************************)
(*                                     Contracts                              *)
(******************************************************************************)

(* variable/function/contract identifier *)
type ide = string

(* address identifier *)
type addr = string

(* Abstract syntax of expressions *)

type expr =
  | BoolConst of bool
  | IntConst of Z.t     (* integer literal (arbitrary precision) *)
  | IntVal of Z.t       (* runtime only: int256 values *)
  | UintVal of Z.t      (* runtime only: uint256 values *)
  | AddrConst of addr
  | BlockNum
  | This
  | Var of ide
  | MapR of expr * expr
  | BalanceOf of expr
  | Not of expr
  | And of expr * expr
  | Or of expr * expr
  | Add of expr * expr
  | Sub of expr * expr
  | Mul of expr * expr
  | Div of expr * expr
  | Eq of expr * expr
  | Neq of expr * expr
  | Leq of expr * expr
  | Lt of expr * expr           
  | Geq of expr * expr
  | Gt of expr * expr
  | IfE of expr * expr * expr           
  | IntCast of expr
  | UintCast of expr
  | AddrCast of expr
  | PayableCast of expr
  | EnumOpt of ide * ide
  | UnknownCast of ide * expr
  | EnumCast of ide * expr
  | ContractCast of ide * expr
  | FunCall of expr * ide * expr * expr list
  | ExecFunCall of cmd
  (* low-level call e_to.call{value: e_value}(calldata), where the calldata is
     either "" (None) or abi.encodeWithSignature(sig, args) (Some sig, args).
     In tinysol, its value is the success flag (the returned bytes are not
     supported): it can only occur in a statement (bool b, ) = e; or (b, ) = e; *)
  | LowCall of expr * expr * string option * expr list
  | ExecLowCall of cmd                  (* Runtime only: the callee body being reduced *)
  | TupleVal of expr list               (* Runtime only: the values returned by a function with
                                           zero or more than one return values *)
  
(* Abstract syntax of commands *)
          
and cmd =
  | Skip
  | Assign of ide * expr                (* Variable assignment *)
  | Decons of ide option list * expr    (* Deconstruction of multiple return values *)
  | MapW of ide * expr * expr           (* Map assignment *)
  | Seq of cmd * cmd                    (* Sequencing *)
  | If of expr * cmd * cmd              (* Conditional command *)
  | Send of expr * expr                 (* send(e1,e2) transfers e2 wei to e1 *)
  | SelfDestruct of expr                (* selfdestruct(e) sends the whole balance to e, without
                                           executing its code, and ends the call frame *)
  | Req of expr                         (* require(e) reverts if e is false *) 
  | Block of local_var_decl list * cmd  (* block with declarations *)
  | ExecBlock of cmd                    (* Runtime only: c is the cmd being reduced *)
  | Decl of local_var_decl              (* Static-time only: Decl is converted into block*)
  | ProcCall of expr * ide * expr * expr list
  | ExecProcCall of cmd                 (* Runtime only: c is the cmd being reduced *)
  | Return of expr list
  | Placeholder                         (* Parse-time only: _ in modifiers, eliminated by Modifiers.make_contract *)

(* Base types *)

and base_type = 
  | IntBT             (* int *)
  | UintBT            (* uint *) 
  | BoolBT            (* bool *)
  | AddrBT of bool    (* address (the bool b in AddrBT(b) tells if the address is payable (b=1) or not (b=0) *)
  | UnknownBT of ide  (* unknown type: specialized by preprocess_contract in EnumBT of ContractBT *)
  | EnumBT of ide     (* enum *)
  | ContractBT of ide (* contract *)

(* Variable types, consisting of:
  - a base type, or
  - a mapping from a base type to another base type
*)

(* Exprval: values associated to (contract and local) variables *)

and var_type = VarT of base_type | MapT of base_type * base_type

and visibility_t = 
  | Public 
  | Private
  | Internal
  | External

and fun_mutability_t = 
  | Payable
  | NonPayable
  | View
  | Pure

and var_mutability_t = 
  | Constant
  | Immutable
  | Mutable

and exprval = 
  | Bool of bool 
  | Int of Z.t         (* int256 *)
  | Uint of Z.t        (* uint256 *)
  | Addr of string
  | Map of (exprval -> exprval)

(* a variable declaration (t,x) consists of:
   - a type t
   - an identifier x of the variable
   - a variable visibility modifier (default is internal)
   - a variable mutability modifier (default is muitable)
 *)

(* Visibility modifiers *)

and var_decl = { 
  ty: var_type; 
  name: ide; 
  visibility: visibility_t; 
  mutability: var_mutability_t; 
  init_value: exprval option 
}

and local_var_decl = { ty: var_type; name: ide; }


let join_mutability (m1 : fun_mutability_t) (m2 : fun_mutability_t) : fun_mutability_t = match (m1,m2) with
  | Payable,_ -> Payable
  | _,Payable -> Payable
  | NonPayable,_ -> NonPayable
  | _,NonPayable -> NonPayable
  | View,_ -> View
  | _,View -> View
  | _ -> Pure

let leq_mutability (m1 : fun_mutability_t) (m2 : fun_mutability_t) : bool = 
  m2 = join_mutability m1 m2


(* Function declarations
  - the constructor is always public, and it can be payable
  - functions can be either public or private, and they can be payable
 *)

type fun_decl =
  | Constr of local_var_decl list * cmd * fun_mutability_t
  | Proc of ide * local_var_decl list * cmd * visibility_t * fun_mutability_t * (base_type list) 

type enum_decl = Enum of (ide * ide list)

(* Contracts consist of:
 - a name (ide)
 - a list of enum declarations 
 - a list of variable declarations (contract state variables)
 - a list of function declarations 
 *)
type contract = Contract of ide * enum_decl list * var_decl list * fun_decl list


(******************************************************************************)
(*                                   Transactions                             *)
(******************************************************************************)

(* Transactions contain:
 - txsender: the address of the transaction sender (either an EOA or a contract address)
 - txto: the address of the called contract
 - txfun: the name of the called function. In a deploy transaction, the txfun is "constructor" and the first argument is the contract code
 - txvars: the list of actual parameters
 - txvalue: the amount of wei transferred from the sender to the caller along with the transaction 
 *)

type transaction = {
  txsender : addr;
  txto : addr;
  txfun : ide;
  txargs : exprval list;
  txvalue : Z.t;
}
