(******************************************************************************)
(*                    Forge test contracts (subset run by tinysol)            *)
(******************************************************************************)

open Ast

(* right-hand side of an assignment/declaration in a test function *)
type test_rhs =
  | RExpr of expr                          (* e *)
  | RNew of ide * expr * expr list         (* new C{value: e}(args) *)

(* statements allowed in the body of a test function *)
type test_stmt =
  | TCall of expr * ide * expr * expr list (* e.f{value: v}(args);  (also vm.cheatcode(args);) *)
  | TTransfer of expr * expr               (* e.transfer(amt); *)
  | TInternal of ide * expr list           (* f(args);  e.g. assertEq(a,b), or a helper function *)
  | TAssign of ide * test_rhs              (* x = rhs; *)
  | TDecl of local_var_decl * test_rhs option (* T x [= rhs]; *)
  | TDiscard of test_rhs                    (* new C{value: v}(args); *)

type test_member =
  | TVar of var_type * ide * test_rhs option             (* state variable of the test contract *)
  | TFun of ide * local_var_decl list * test_stmt list   (* setUp, test_*, helpers *)

type test_contract = TestContract of ide * test_member list
