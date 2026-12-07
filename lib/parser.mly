%{
open Ast
open Cli_ast
open Test_ast

(* address literals are case-insensitive: 0x00Ab and 0xab denote the same address *)
let normalize_addr (a : string) : string =
  let digits = String.lowercase_ascii (String.sub a 2 (String.length a - 2)) in
  let rec strip i = if i < String.length digits - 1 && digits.[i] = '0' then strip (i+1) else i in
  let i = strip 0 in
  "0x" ^ String.sub digits i (String.length digits - i)

(* integer literals have arbitrary precision *)
let int_lit (n : string) : Z.t = Z.of_string n

(* integer literals denoting small numbers (e.g., block numbers) *)
let small_int_lit (n : string) : int = match int_of_string_opt n with
  | Some i -> i
  | None -> failwith ("integer literal " ^ n ^ " is too large")

(* the branches of if are not wrapped in a block (blockify adds the needed blocks) *)
let unblock = function Block([], c) -> c | c -> c

(* the only call option other than value, in test statements *)
let check_gas_opt (g : string) : unit =
  if g <> "gas" then failwith ("unknown call option " ^ g)

(* components of a destructuring assignment/declaration *)
type decons_component = DEmpty | DVar of ide | DDecl of local_var_decl

(* (x1, ..., xn) = e  or  (T1 x1, ..., Tn xn) = e, where some components can be empty.
   As in Solidity, the two forms cannot be mixed *)
let decons cl e =
  let is_var = function DVar _ -> true | _ -> false in
  let is_decl = function DDecl _ -> true | _ -> false in
  if List.exists is_var cl && List.exists is_decl cl then
    failwith "destructuring: cannot mix declarations and assignments"
  else
    let xl = List.map (function DEmpty -> None | DVar x -> Some x | DDecl vd -> Some vd.name) cl in
    let dl = List.filter_map (function DDecl vd -> Some vd | _ -> None) cl in
    List.fold_right (fun vd acc -> Seq(Decl vd, acc)) dl (Decons(xl, e))

(* functions must have exactly one visibility specifier *)
let proc f al atl ret c = match Modifiers.split_attrs f atl with
  | (Some v, m, mods) -> (Proc(f,al,c,v,m,ret), mods)
  | (None, _, _) -> failwith ("function " ^ f ^ ": missing visibility specifier")
%}

%token TRUE
%token FALSE
%token NOT
%token AND
%token OR
%token PLUS
%token MINUS
%token MUL
%token DIV
%token EQ
%token NEQ
%token LEQ
%token LT
%token GEQ
%token GT
%token DOT
%token <string> ID
%token <string> CONST
%token <string> STRING
%token <string> ADDRLIT

%token SKIP
%token TAKES
%token ADDTAKES
%token SUBTAKES
%token CMDSEP
%token IF
%token ELSE
%token REQ

%token LPAREN
%token RPAREN
%token LBRACE
%token RBRACE
%token LSQUARE
%token RSQUARE
%token MAPSTO
%token MAPPING
%token ENUM
%token EOF

%token CONTRACT
%token NEW
%token IS
%token CONSTR
%token FUN
%token RECEIVE
%token FALLBACK
%token CALL
%token ABIENCODESIG
%token RETURN
%token INT
%token UINT
%token BOOL
%token ADDR
%token THIS
%token MSGSENDER
%token MSGVALUE
%token BALANCE
%token TRANSFER
%token SELFDESTRUCT
%token COLON
%token QMARK
%token VALUE
%token ARGSEP
%token PUBLIC
%token PRIVATE
%token INTERNAL
%token EXTERNAL
%token VIEW
%token PURE
%token PAYABLE
%token IMMUTABLE
%token CONSTANT
%token RETURNS 
%token MODIFIER
%token UNDERSCORE

%token FAUCET
%token DEPLOY
%token ASSERT
%token LASTREVERTED
%token BLOCKNUM

%token PRAGMA
%token SOLIDITY
%token CARET
%token <string> VERSION

%left OR
%left AND
%nonassoc NOT
%nonassoc EQ NEQ LEQ GEQ LT GT
%left PLUS MINUS
%nonassoc UMINUS
%left DIV MUL


%nonassoc THEN
%nonassoc ELSE

%start <contract> contract
%type <exprval> value
%type <var_decl> var_decl
%type <local_var_decl> local_var_decl
%type <visibility_t> visibility_t
%type <fun_decl * Modifiers.modifier_inv list> fun_decl
%type <cmd> cmd
%type <local_var_decl list> formal_args
%type <expr> expr 

%start <cmd> cmd_eof
%start <expr> expr_eof

%start <transaction> transaction
%start <cli_cmd> cli_cmd
%start <test_contract> test_contract


%%

contract:
  | opt_pragma; CONTRACT; c=ID; LBRACE; ml = list(contract_member); RBRACE; EOF { Modifiers.make_contract c ml }
;

(* contract members can be declared in any order *)
contract_member:
  | e = enum_decl { Modifiers.MEnum e }
  | vd = var_decl; CMDSEP { Modifiers.MVar vd }
  | md = modifier_decl { Modifiers.MMod md }
  | fd = fun_decl { Modifiers.MFun (fst fd, snd fd) }
;

/* modifier m(T1 x1, ...) { c }, where c contains the placeholder _; (the parameters are optional) */
modifier_decl:
  | MODIFIER; m = ID; pl = loption(delimited(LPAREN, separated_list(ARGSEP, local_var_decl), RPAREN)); LBRACE; c = opt_cmd; RBRACE
    { { Modifiers.mname = m; mparams = pl; mbody = c } }
;

rel_version:
  | GEQ {}
  | LEQ {}
  | TAKES {}

opt_pragma:
  | PRAGMA; SOLIDITY; rel_version; VERSION; CMDSEP { }
  | PRAGMA; SOLIDITY; CARET; VERSION; CMDSEP { }
  | /* empty */ { }

enum_decl:
  | ENUM; x = ID; LBRACE; ol = separated_list(ARGSEP, ID); RBRACE { Enum(x,ol) }; 

actual_args:
  | a = separated_list(ARGSEP, value) { a } ;

value:
  | n = CONST { Int (int_lit n) }
  | s = STRING { Addr s }
  | TRUE { Bool true }
  | FALSE { Bool false }

(* calldata of low-level calls: "" or abi.encodeWithSignature(sig, args) *)
calldata:
  | s = STRING { if s = "" then (None, []) else failwith "unsupported calldata: only \"\" and abi.encodeWithSignature(...) are supported" }
  | ABIENCODESIG; LPAREN; s = STRING; args = list(preceded(ARGSEP, expr)); RPAREN { (Some s, args) }
;

opt_weivalue:
  | LBRACE; VALUE; COLON; e_value = expr; RBRACE; { e_value }
  | { IntConst Z.zero }

expr:
  | n = CONST { IntConst(int_lit n) }
  | s = STRING { AddrConst(s) }
  | THIS { This }
  | MSGSENDER { Var("msg.sender") }
  | MSGVALUE { Var("msg.value") }
  | e = expr; DOT; BALANCE { BalanceOf(e) }
  | e = expr; DOT; o = ID { match e with Var(x) -> EnumOpt(x,o) | _ -> failwith "enum parser error"}
  | e1 = expr; LPAREN; e2 = expr; RPAREN { match e1 with Var(x) -> UnknownCast(x,e2) | _ -> failwith "enum parser error"}
  | e_to = expr; DOT; f = ID; e_value = opt_weivalue; LPAREN; e_args = separated_list(ARGSEP, expr); RPAREN { FunCall(e_to,f,e_value,e_args) }
  | e_to = expr; DOT; CALL; e_value = opt_weivalue; LPAREN; d = calldata; RPAREN { LowCall(e_to,e_value,fst d,snd d) }
  | TRUE { BoolConst true }
  | FALSE { BoolConst false }
  | BLOCKNUM { BlockNum }
  | NOT; e=expr { Not e }
  /* -e is (-1)*e: as in Solidity, it is only defined for signed integers */
  | MINUS; e=expr %prec UMINUS { Mul(IntConst Z.minus_one, e) }
  | e1=expr; AND; e2=expr { And(e1,e2) }
  | e1=expr; OR; e2=expr { Or(e1,e2) }
  | e1=expr; PLUS; e2=expr { Add(e1,e2) }
  | e1=expr; MINUS; e2=expr { Sub(e1,e2) }
  | e1=expr; MUL; e2=expr { Mul(e1,e2) }
  | e1=expr; DIV; e2=expr { Div(e1,e2) }
  | e1=expr; EQ; e2=expr { Eq(e1,e2) }
  | e1=expr; NEQ; e2=expr { Neq(e1,e2) }
  | e1=expr; LEQ; e2=expr { Leq(e1,e2) }
  | e1=expr; LT; e2=expr { Lt(e1,e2) }
  | e1=expr; GEQ; e2=expr { Geq(e1,e2) }
  | e1=expr; GT; e2=expr { Gt(e1,e2) }
  | e1=expr; LSQUARE; e2=expr; RSQUARE { MapR(e1,e2) }
  | LPAREN; e1 = expr; RPAREN; QMARK; e2 = expr; COLON; e3 = expr { IfE(e1,e2,e3) }
  | INT; LPAREN; e=expr; RPAREN; { IntCast(e) }
  | UINT; LPAREN; e=expr; RPAREN; { UintCast(e) }
  | ADDR; LPAREN; a=ADDRLIT; RPAREN; { AddrConst(normalize_addr a) }
  | ADDR; LPAREN; e=expr; RPAREN; { AddrCast(e) }
  | PAYABLE; LPAREN; e=expr; RPAREN; { PayableCast(e) }
  | x = ID { Var(x) }
  | LPAREN; e = expr; RPAREN { e }
;

expr_eof:
  | e = expr; EOF { e }
;

base_type:
  | INT  { IntBT  }
  | UINT { UintBT }
  | BOOL { BoolBT }
  | ADDR; p = opt_payable { AddrBT(p) }

opt_id:
  | ID { }
  | /* empty */ { }

var_type:
  | t = base_type; { VarT(t) }
  | MAPPING; LPAREN; t1 = base_type; opt_id; MAPSTO; t2 = base_type; opt_id; RPAREN { MapT(t1,t2) }

visibility_t:
  | PUBLIC    { Public }
  | PRIVATE   { Private }
  | INTERNAL  { Internal }
  | EXTERNAL  { External }
;

(* state variables cannot be external *)
var_visibility_t:
  | PUBLIC    { Public }
  | PRIVATE   { Private }
  | INTERNAL  { Internal }
;

opt_var_visibility_t:
  | v = var_visibility_t { v }
  | /* default */ { Internal }

opt_var_mutability_t:
  | CONSTANT { Constant }
  | IMMUTABLE { Immutable }
  | /* default */ { Mutable }

opt_var_modifiers:
  | v = opt_var_visibility_t; m = opt_var_mutability_t { (v,m) }
  | m = opt_var_mutability_t v = opt_var_visibility_t; { (v,m) }

opt_init_value:
  | TAKES; v = value; { Some v }
  | /* default */ { None }
  
var_decl:
  | t = var_type; v_i = opt_var_modifiers; x = ID; iv = opt_init_value { { ty = t; name = x; visibility = fst v_i; mutability = snd v_i; init_value = iv } }
  | t = ID; v_i = opt_var_modifiers; x = ID { { ty = VarT(UnknownBT(t)); name = x; visibility = fst v_i; mutability = snd v_i; init_value = None } }
;

local_var_decl:
  | t = var_type; x = ID { { ty = t; name = x; } }
  | t = ID; x = ID { { ty = VarT(UnknownBT(t)); name = x; } }
;

decons_component:
  | x = ID; { DVar x }
  | vd = local_var_decl; { DDecl vd }
  | /* empty */ { DEmpty }

nonseq_cmd:
  | SKIP; CMDSEP;  { Skip }
  | REQ; e = expr; CMDSEP; { Req(e) } 
  | RETURN; LPAREN; el = separated_nonempty_list(ARGSEP, expr); RPAREN; CMDSEP; { Return(el) } 
  | RETURN; e = expr; CMDSEP; { Return([e]) } 
  | x = ID; TAKES; e = expr; CMDSEP; { Assign(x,e) }
  | x = ID; ADDTAKES; e = expr; CMDSEP; { Assign(x,Add(Var(x),e)) }
  | x = ID; SUBTAKES; e = expr; CMDSEP; { Assign(x,Sub(Var(x),e)) }
  | x = ID; LSQUARE; ek = expr; RSQUARE; TAKES; ev = expr; CMDSEP; { MapW(x,ek,ev) }
  | x = ID; LSQUARE; ek = expr; RSQUARE; ADDTAKES; ev = expr; CMDSEP; { MapW(x,ek,Add(MapR(Var x,ek),ev)) }
  | x = ID; LSQUARE; ek = expr; RSQUARE; SUBTAKES; ev = expr; CMDSEP; { MapW(x,ek,Sub(MapR(Var x,ek),ev)) }
  | rcv = expr; DOT; TRANSFER; LPAREN; amt=expr; RPAREN; CMDSEP; { Send(rcv,amt) }
  | SELFDESTRUCT; LPAREN; e = expr; RPAREN; CMDSEP; { SelfDestruct(e) }
  | vd = local_var_decl; CMDSEP; { Decl(vd) }
  /* the placeholder _ in modifiers */
  | UNDERSCORE; CMDSEP; { Placeholder }
  | e_to = expr; DOT; f = ID; e_value = opt_weivalue; LPAREN; e_args = separated_list(ARGSEP, expr); RPAREN; CMDSEP; { ProcCall(e_to,f,e_value,e_args) }
  /* destructuring assignment (x, , z) = e; or declaration (T1 x, , T3 z) = e; */
  | LPAREN; cl = separated_nonempty_list(ARGSEP,decons_component); RPAREN; TAKES; e = expr; CMDSEP; { decons cl e }
;

(* a single statement: the branches of if are statements, not sequences *)
stmt:
  | c = nonseq_cmd { c }
  | LBRACE; c = cmd; RBRACE { Block([], c) }
  | LBRACE; RBRACE { Skip }
  | IF LPAREN; e = expr; RPAREN; c1 = stmt; ELSE; c2 = stmt { If(e, unblock c1, unblock c2) }
  /* dangling else: an else belongs to the innermost if */
  | IF LPAREN; e = expr; RPAREN; c1 = stmt %prec THEN { If(e, unblock c1, Skip) }
;

(* a nonempty sequence of statements *)
cmd:
  | c = stmt { c }
  | c1 = stmt; c2 = cmd { Seq(c1,c2) }
;

cmd_eof:
  | c = cmd; EOF { c }
;

opt_returns:
  | RETURNS; LPAREN; tl = separated_list(ARGSEP, base_type); RPAREN { tl }
  | /* no return */ { [] }

opt_cmd:
  | c = cmd { c}
  | { Skip }

opt_payable:
  | PAYABLE { true }
  | /* empty */ { false }

(* visibility, mutability, and modifier invocations, in any order *)
fun_attr:
  | v = visibility_t { Modifiers.AVis v }
  | PURE { Modifiers.AMut Pure }
  | VIEW { Modifiers.AMut View }
  | PAYABLE { Modifiers.AMut Payable }
  | m = ID { Modifiers.AMod (m, []) }
  | m = ID; LPAREN; el = separated_list(ARGSEP, expr); RPAREN { Modifiers.AMod (m, el) }
;

fun_decl:
  /* constructor(al) [payable] [modifiers] { c } */ 
  | CONSTR; LPAREN; al = formal_args; RPAREN; atl = list(fun_attr); LBRACE; c = opt_cmd; RBRACE
    { match Modifiers.split_attrs "constructor" atl with
      | (None, m, mods) -> (Constr(al,c,m), mods)
      | (Some _, _, _) -> failwith "constructor: visibility specifiers are not allowed" }
  /* function f(al) visibility [mutability] [modifiers] returns(r)? { c } */
  | FUN; f = ID; LPAREN; al = formal_args; RPAREN; atl = list(fun_attr); ret = opt_returns; LBRACE; c = opt_cmd; RBRACE
    { proc f al atl ret c }
  | RECEIVE; LPAREN; al = formal_args; RPAREN; atl = list(fun_attr); ret = opt_returns; LBRACE; c = opt_cmd; RBRACE
    { proc "receive" al atl ret c }
  | FALLBACK; LPAREN; al = formal_args; RPAREN; atl = list(fun_attr); ret = opt_returns; LBRACE; c = opt_cmd; RBRACE
    { proc "fallback" al atl ret c }
;

formal_args:
  | a = separated_list(ARGSEP, formal_arg) { a } ;

formal_arg:
  | INT;  x = ID { { ty = VarT(IntBT); name = x; } }
  | UINT; x = ID { { ty = VarT(UintBT); name = x; } }
  | BOOL; x = ID { { ty = VarT(BoolBT); name = x; } }
  | ADDR; p = opt_payable; x = ID { { ty = VarT(AddrBT(p)); name = x; } }
;

opt_weivalue_tx:
  | LBRACE; VALUE; COLON; n = CONST; RBRACE; { int_lit n }
  | { Z.zero }

transaction:
  | s = ADDRLIT; COLON; c = ADDRLIT; v = opt_weivalue_tx; LPAREN; al = actual_args; RPAREN 
  { { txsender = s;
      txto = c;
      txfun = "constructor";
      txargs = al;
      txvalue = v;
  } }
  | s = ADDRLIT; COLON; c = ADDRLIT; DOT; f = ID; v = opt_weivalue_tx; LPAREN; al = actual_args; RPAREN 
  { { txsender = s;
      txto = c;
      txfun = f;
      txargs = al;
      txvalue = v;
  } }
  | s = ADDRLIT; COLON; c = ADDRLIT; DOT; RECEIVE; v = opt_weivalue_tx; LPAREN; al = actual_args; RPAREN 
  { { txsender = s;
      txto = c;
      txfun = "receive";
      txargs = al;
      txvalue = v;
  } }
;

cli_cmd:
  | tx = transaction { CallFun tx }
  | FAUCET; a = ADDRLIT; n = CONST { Faucet(a, int_lit n) }
  | DEPLOY; tx = transaction; contract_name = STRING; filename = STRING { Deploy(tx,contract_name,filename) }
  | ASSERT; a = ADDRLIT; e = expr; EOF; { Assert(a,e) }
  | ASSERT; LASTREVERTED { LastReverted }
  | ASSERT; NOT; LASTREVERTED { NotLastReverted }
  | BLOCKNUM; TAKES; n = CONST; { SetBlockNum(small_int_lit n) }
;

/******************************************************************************/
/*            Forge test contracts (the subset executed by tinysol test)      */
/******************************************************************************/

test_contract:
  | CONTRACT; c = ID; option(preceded(IS, separated_nonempty_list(ARGSEP, ID))); LBRACE; ml = list(test_member); RBRACE; EOF
    { TestContract(c, ml) }
;

test_var_type:
  | t = var_type { t }
  | t = ID { VarT(UnknownBT(t)) }
;

test_var_modifier:
  | var_visibility_t { }
  | CONSTANT { }
  | IMMUTABLE { }
;

test_fun_modifier:
  | visibility_t { }
  | VIEW { }
  | PURE { }
  | PAYABLE { }
;

test_member:
  | t = test_var_type; list(test_var_modifier); x = ID; r = option(preceded(TAKES, test_rhs)); CMDSEP
    { TVar(t, x, r) }
  | FUN; f = ID; LPAREN; al = formal_args; RPAREN; list(test_fun_modifier); LBRACE; b = list(test_stmt); RBRACE
    { TFun(f, al, b) }
;

test_rhs:
  | e = expr { RExpr e }
  | NEW; c = ID; v = opt_weivalue; LPAREN; al = separated_list(ARGSEP, expr); RPAREN { RNew(c, v, al) }
;

/* the options of a call in a test statement: {value: v}, {gas: g}, or both.
   The gas limit is ignored: the interpreter never runs out of gas (the
   semantics allows any call to run out of gas, see docs/semantics.md) */
test_callopts:
  | v = opt_weivalue { v }
  | LBRACE; g = ID; COLON; expr; RBRACE { check_gas_opt g; IntConst Z.zero }
  | LBRACE; VALUE; COLON; v = expr; ARGSEP; g = ID; COLON; expr; RBRACE { check_gas_opt g; v }
  | LBRACE; g = ID; COLON; expr; ARGSEP; VALUE; COLON; v = expr; RBRACE { check_gas_opt g; v }
;

/* what may follow "target." in a statement */
test_call_suffix:
  | f = ID; v = test_callopts; LPAREN; al = separated_list(ARGSEP, expr); RPAREN; CMDSEP
    { fun t -> TCall(t, f, v, al) }
  | TRANSFER; LPAREN; amt = expr; RPAREN; CMDSEP
    { fun t -> TTransfer(t, amt) }
;

/* Statements cannot start with an arbitrary expression: call targets are
   restricted to x, C(e), address(e), payable(e), this. 
   This avoids conflicts between internal calls f(..) and casts C(e). */
test_stmt:
  | f = ID; LPAREN; al = separated_list(ARGSEP, expr); RPAREN; CMDSEP
    { TInternal(f, al) }
  | f = ID; LPAREN; al = separated_list(ARGSEP, expr); RPAREN; DOT; k = test_call_suffix
    { match al with [e] -> k (UnknownCast(f, e)) | _ -> failwith ("test parser: bad call target " ^ f) }
  | x = ID; DOT; k = test_call_suffix { k (Var x) }
  | THIS; DOT; k = test_call_suffix { k This }
  | ADDR; LPAREN; e = expr; RPAREN; DOT; k = test_call_suffix { k (AddrCast e) }
  | PAYABLE; LPAREN; e = expr; RPAREN; DOT; k = test_call_suffix { k (PayableCast e) }
  | x = ID; TAKES; r = test_rhs; CMDSEP { TAssign(x, r) }
  | x = ID; ADDTAKES; e = expr; CMDSEP { TAssign(x, RExpr(Add(Var x, e))) }
  | x = ID; SUBTAKES; e = expr; CMDSEP { TAssign(x, RExpr(Sub(Var x, e))) }
  | vd = local_var_decl; r = option(preceded(TAKES, test_rhs)); CMDSEP { TDecl(vd, r) }
  | ASSERT; LPAREN; e = expr; RPAREN; CMDSEP { TInternal("assert", [e]) }
  | NEW; c = ID; v = opt_weivalue; LPAREN; al = separated_list(ARGSEP, expr); RPAREN; CMDSEP { TDiscard(RNew(c, v, al)) }
;
