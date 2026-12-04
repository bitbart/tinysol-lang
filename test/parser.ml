open TinysolLib.Ast
open TinysolLib.Utils

(********************************************************************************
 test_parse_cmd : (command, expected AST)
 ********************************************************************************)

let test_parse_cmd (c : string) (t : cmd) =
  c
  |> parse_cmd
  |> blockify_cmd
  |> fun x -> x = t

let%test "test_parse_cmd_1" = test_parse_cmd
  "skip;" 
  Skip  

let%test "test_parse_cmd_2" = test_parse_cmd
  "x=51;"
  (Assign("x",IntConst (Z.of_int 51)))  

let%test "test_parse_cmd_3" = test_parse_cmd
  "{ int x; x=51; }" 
  (Block([{ ty=VarT(IntBT); name="x"; }],Assign("x",IntConst (Z.of_int 51))))  

let%test "test_parse_cmd_4" = test_parse_cmd
  "{ int x; x=51; x=x+1; }"
  (Block([{ ty=VarT(IntBT); name="x"}],Seq(Assign("x",IntConst (Z.of_int 51)),Assign("x",Add(Var "x",IntConst (Z.of_int 1))))))  

let%test "test_parse_cmd_5" = test_parse_cmd
  "{ int x; x=51; x=x+1; skip; }" 
  (Block([{ ty=VarT(IntBT); name="x"}],
    Seq(
      Assign("x",IntConst (Z.of_int 51)),
      Seq(
        Assign("x",Add(Var "x",IntConst (Z.of_int 1))),
        Skip
      )
    )))

let%test "test_parse_cmd_6" = test_parse_cmd
  "{ uint x; mapping (uint => int) m; x = m[x+1]; }"
  (Block ([{ ty=VarT(UintBT); name="x" }; { ty=MapT (UintBT, IntBT); name="m" }],
  Assign ("x", MapR (Var "m", Add (Var "x", IntConst (Z.of_int 1))))))

let%test "test_parse_cmd_7" = test_parse_cmd
  "{ mapping (uint => uint) m; m[0] = m[0]+1; }"
  (Block ([{ ty = MapT (UintBT, UintBT); name="m" }],
 MapW ("m", IntConst (Z.of_int 0), Add (MapR (Var "m", IntConst (Z.of_int 0)), IntConst (Z.of_int 1)))))

let%test "test_parse_cmd_8" = test_parse_cmd
  "{ mapping (uint => uint) m; m[m[0]] = m[m[1]+2]+3; }"
  (Block ([{ ty=MapT (UintBT, UintBT); name="m" }],
 MapW ("m", MapR (Var "m", IntConst (Z.of_int 0)),
  Add (MapR (Var "m", Add (MapR (Var "m", IntConst (Z.of_int 1)), IntConst (Z.of_int 2))),
   IntConst (Z.of_int 3)))))

let%test "test_parse_cmd_9" = test_parse_cmd
  "x = (true)?1:0;"
  (Assign ("x", IfE (BoolConst true, IntConst (Z.of_int 1), IntConst (Z.of_int 0))))

let%test "test_parse_cmd_10" = test_parse_cmd
  "x = (true)?(false)?0:1:2;"
  (Assign ("x", IfE (BoolConst true, IfE (BoolConst false, IntConst (Z.of_int 0), IntConst (Z.of_int 1)), IntConst (Z.of_int 2))))

let%test "test_parse_cmd_11" = test_parse_cmd
  "x = (true)?0:(false)?0:1;"
  (Assign ("x", IfE (BoolConst true, IntConst (Z.of_int 0), IfE (BoolConst false, IntConst (Z.of_int 0), IntConst (Z.of_int 1)))))

let%test "test_parse_cmd_12" = test_parse_cmd
  "x = x / 2;" 
  (Assign ("x", Div(Var "x", IntConst (Z.of_int 2))))

let%test "test_parse_cmd_13" = test_parse_cmd
  "x = 100 / 2 * 5;" 
  (Assign ("x", Mul(Div(IntConst (Z.of_int 100), IntConst (Z.of_int 2)), IntConst (Z.of_int 5))))

let%test "test_parse_cmd_14" = test_parse_cmd
  "x = 100 / 2 / 5;" 
  (Assign ("x", Div(Div(IntConst (Z.of_int 100), IntConst (Z.of_int 2)), IntConst (Z.of_int 5))))

let%test "test_parse_cmd_15" = test_parse_cmd
  "x = 100 * 2 / 5;" 
  (Assign ("x", Div(Mul(IntConst (Z.of_int 100), IntConst (Z.of_int 2)), IntConst (Z.of_int 5))))

let%test "test_parse_contract_1" = try 
  let _ = parse_contract
    "contract C {
        function f(mapping (uint => uint) m) public { m[0] = 1; }
    }"
  in false 
  with _ -> true

let%test "test_parse_contract_2" = try
  parse_contract
  "contract C { uint x; function f() public { x = block.number; } }"
  = 
  (Contract ("C", [], [{ ty=VarT(UintBT); name="x"; visibility=Internal; mutability=Mutable; init_value = None }],
  [Proc ("f", [], Assign ("x", BlockNum), Public, NonPayable, [])]))
  with _ -> false

let%test "test_parse_contract_3" = try
  parse_contract
  "contract C { uint immutable private x; function f() public { x = block.number; } }"
  = 
  (Contract ("C", [], [{ ty=VarT(UintBT); name="x"; visibility=Private; mutability=Immutable; init_value = None }],
  [Proc ("f", [], Assign ("x", BlockNum), Public, NonPayable, [])]))
  with _ -> false

let test_parse (c : string) (b : bool) =
  (try let _ = parse_contract c in true with _ -> false) = b

let%test "test_parse_contract_3" = test_parse 
  "contract C {
      int immutable x;
      function f(int y) public { y=x; }
  }"
  true

let%test "test_parse_contract_4" = test_parse
  "contract C {
      int x;
      function f(int immutable y) public { x=y; }
  }"
  false 

let%test "test_parse_contract_5" = test_parse
  "contract C { 
    address payable a; 
    function f() public payable { a.transfer(address(this).balance); } 
  }"
  true

let%test "test_parse_contract_6" = test_parse 
  "contract C { 
    function f(address payable a) public payable { a.transfer(address(this).balance); } 
  }"
  true

let%test "test_parse_contract_7" = test_parse 
  "contract C { enum State {IDLE, REQ} uint x; function f() public { x = x+1; } }"
  true

let%test "test_parse_contract_8" = test_parse
  "contract C { enum State {IDLE, REQ} State s; function f() public { s = State.REQ; } }"
  true

let%test "test_parse_contract_9" = test_parse
  "contract C { function f() public view payable { } }"
  false

let%test "test_parse_contract_10" = test_parse
  "contract C { function f() public view payable { } }"
  false

let%test "test_parse_contract_11" = test_parse
  "contract C { function f() public payable pure { } }"
  false

let%test "test_parse_contract_12" = test_parse
  "contract C { function f() payable public  { } }"
  true

let%test "test_parse_contract_13" = test_parse
  "contract C { function f() view public payable { } }"
  false

let%test "test_parse_contract_14" = test_parse
  "contract C { function f() view public { } }"
  true

let%test "test_parse_contract_15" = test_parse
  "contract C { function f() public { } }"
  true

let%test "test_parse_contract_16" = test_parse
  "contract C { function f() view payable { } }"
  false

let%test "test_parse_contract_17" = test_parse
  "contract C { int constant N=1; }"
  true

let%test "test_parse_contract_18" = test_parse
  "contract C { int constant immutable N=1; }"
  false

let%test "test_parse_contract_19" = test_parse
  "contract C { int private immutable N=1; }"
  true

let%test "test_parse_contract_19b" = test_parse
  "contract C { int public constant N=1; }"
  true

let%test "test_parse_contract_20" = test_parse
  "contract C { uint x; bool b; function f() public returns (uint,bool) { } }"
  true

let%test "test_parse_contract_21" = test_parse
  "contract C { uint x; bool b; function f() public returns (uint,bool) { return(x,b); } }"
  true

let%test "test_parse_contract_22" = test_parse
  "contract C { uint x; bool b; 
    function f() public returns (uint,bool) { return(x,b); }
    function g() public { int y; bool z; (y,z) = this.f(); }
  }"
  true

let%test "test_parse_contract_23" = test_parse
  "contract C { uint x; bool b; 
    function f() public returns (uint,bool) { return(x,b); }
    function g() public { int y; (y,) = this.f(); }
  }"
  true

let%test "test_parse_contract_24" = test_parse
  "contract C { enum E {A, B} address c;
    function f() public { D d; d = D(c); }
  }"
  true

let%test "test_parse_contract_25" = test_parse
  "contract C { enum E {A, B} address c;
    function f() public { require(true); D d; d = D(c); }
  }"
  true
(* state variables can be public, private or internal, but not external *)

let%test "test_parse_contract_26" = test_parse
  "contract C {
    int external x;
    constructor() { x = 1; }
    function f() external view returns (int) { return(x); }
  }"
  false

let%test "test_parse_contract_27" = test_parse
  "contract C {
    int public x;
    int private y;
    int internal z;
    int w;
    uint public constant N = 1;
    uint immutable private M = 2;
    function f() external view returns (int) { return(x); }
  }"
  true

let%test "test_parse_contract_28" = test_parse
  "contract C { mapping (uint => uint) external m; }"
  false

let%test "test_parse_contract_29" = test_parse
  "contract C { uint constant external N = 1; }"
  false

(* parsing of function declarations and function calls
   (formerly contracts/c3.sol). These contracts are only meant to be parsed:
   they are not well-typed (e.g., f4 returns a value but declares no return
   type, and f5 is declared twice) *)

let%test "test_parse_funcall_0" = test_parse
  "contract C {
    function g() public returns(uint) { return 1; }
  }"
  true

let%test "test_parse_funcall_all" = test_parse
  "contract C3 {
    uint x;
    C c;

    // test parsing of function declarations and function calls
    function f0() public { }
    function f1() public { x = c.g(); }
    function f2() public { x = c.g{value:1+2}(1,true); }
    function f3() public { x = c.g{value:x}(1+1); }
    function f4() public { return x; }
    function f5() public { if (1+1>1) return x; else return 2; }
    function f5() public { if (1+1>1) { return x; return 1; } else return 2; }
    function f6() public { return c.g(); }
    function f7() public { c.g{value:1}(); }
    function f8() public { if (c.g()) c.g{value:1}(); else c.g(); }
    function f9() public returns (uint) { return 1; }
    function f10() public returns(int) { }
    function f11() public returns(address) { skip; }
    function f12() public returns(address payable) { skip; }
  }"
  true

let%test "test_parse_funcall_1" = test_parse
  "contract C3 { uint x; C c; function f0() public { } }"
  true

let%test "test_parse_funcall_2" = test_parse
  "contract C3 { uint x; C c; function f1() public { x = c.g(); } }"
  true

let%test "test_parse_funcall_3" = test_parse
  "contract C3 { uint x; C c; function f2() public { x = c.g{value:1+2}(1,true); } }"
  true

let%test "test_parse_funcall_4" = test_parse
  "contract C3 { uint x; C c; function f3() public { x = c.g{value:x}(1+1); } }"
  true

let%test "test_parse_funcall_5" = test_parse
  "contract C3 { uint x; C c; function f4() public { return x; } }"
  true

let%test "test_parse_funcall_6" = test_parse
  "contract C3 { uint x; C c; function f5() public { if (1+1>1) return x; else return 2; } }"
  true

let%test "test_parse_funcall_7" = test_parse
  "contract C3 { uint x; C c; function f5() public { if (1+1>1) { return x; return 1; } else return 2; } }"
  true

let%test "test_parse_funcall_8" = test_parse
  "contract C3 { uint x; C c; function f6() public { return c.g(); } }"
  true

let%test "test_parse_funcall_9" = test_parse
  "contract C3 { uint x; C c; function f7() public { c.g{value:1}(); } }"
  true

let%test "test_parse_funcall_10" = test_parse
  "contract C3 { uint x; C c; function f8() public { if (c.g()) c.g{value:1}(); else c.g(); } }"
  true

let%test "test_parse_funcall_11" = test_parse
  "contract C3 { uint x; C c; function f9() public returns (uint) { return 1; } }"
  true

let%test "test_parse_funcall_12" = test_parse
  "contract C3 { uint x; C c; function f10() public returns(int) { } }"
  true

let%test "test_parse_funcall_13" = test_parse
  "contract C3 { uint x; C c; function f11() public returns(address) { skip; } }"
  true

let%test "test_parse_funcall_14" = test_parse
  "contract C3 { uint x; C c; function f12() public returns(address payable) { skip; } }"
  true

(* if: the branches are single statements, the statements after an if without
   else are not part of its branch, else-if chains, dangling else *)

let%test "test_parse_if_1" = test_parse_cmd
  "if (b) x = 1; y = 2;"
  (Seq(If(Var "b", Assign("x",IntConst (Z.of_int 1)), Skip), Assign("y",IntConst (Z.of_int 2))))

let%test "test_parse_if_2" = test_parse_cmd
  "if (b) { x = 1; } y = 2;"
  (Seq(If(Var "b", Assign("x",IntConst (Z.of_int 1)), Skip), Assign("y",IntConst (Z.of_int 2))))

let%test "test_parse_if_3" = test_parse_cmd
  "if (b) x = 1; else if (c) x = 2; else x = 3;"
  (If(Var "b", Assign("x",IntConst (Z.of_int 1)), If(Var "c", Assign("x",IntConst (Z.of_int 2)), Assign("x",IntConst (Z.of_int 3)))))

let%test "test_parse_if_4" = test_parse_cmd
  "if (b) if (c) x = 1; else x = 2;"
  (If(Var "b", If(Var "c", Assign("x",IntConst (Z.of_int 1)), Assign("x",IntConst (Z.of_int 2))), Skip))

let%test "test_parse_if_5" = test_parse_cmd
  "if (b) { } else { x = 1; y = 2; }"
  (If(Var "b", Skip, Seq(Assign("x",IntConst (Z.of_int 1)), Assign("y",IntConst (Z.of_int 2)))))

let%test "test_parse_if_6" = test_parse_cmd
  "if (b) return 0; x = 1; return 2;"
  (Seq(If(Var "b", Return [IntConst (Z.of_int 0)], Skip), Seq(Assign("x",IntConst (Z.of_int 1)), Return [IntConst (Z.of_int 2)])))

(* low-level calls and fallback *)

let%test "test_parse_lowcall_1" = test_parse_cmd
  "(bool b, ) = a.call{value: 2}(abi.encodeWithSignature(\"f(uint256)\", 51));"
  (Block([{ ty = VarT(BoolBT); name = "b" }],
    Decons([Some "b"; None], LowCall(Var "a", IntConst (Z.of_int 2), Some "f(uint256)", [IntConst (Z.of_int 51)]))))

let%test "test_parse_lowcall_2" = test_parse_cmd
  "(b, ) = a.call(\"\");"
  (Decons([Some "b"; None], LowCall(Var "a", IntConst (Z.of_int 0), None, [])))

let%test "test_parse_lowcall_3" = test_parse_cmd
  "(b, ) = a.call(abi.encodeWithSignature(\"g(int256,bool)\", x + 1, true));"
  (Decons([Some "b"; None], LowCall(Var "a", IntConst (Z.of_int 0), Some "g(int256,bool)", [Add(Var "x", IntConst (Z.of_int 1)); BoolConst true])))

let%test "test_parse_lowcall_4" = test_parse
  "contract C {
    uint x;
    fallback() external payable { x += 1; }
    function f(address a) public { (bool b, ) = a.call(\"\"); require(b); }
  }"
  true

(* unsupported: raw calldata, returned bytes *)
let%test "test_parse_lowcall_5" = test_parse
  "contract C { function f(address a) public { (bool b, ) = a.call(\"abc\"); } }"
  false

let%test "test_parse_lowcall_6" = test_parse
  "contract C { function f(address a) public { (bool b, bytes memory d) = a.call(\"\"); } }"
  false

(********************************************************************************
 modifiers (expanded at parse time)
 ********************************************************************************)

let fun_body (c : string) (f : ide) : cmd =
  match parse_contract c with
  | Contract(_,_,_,fdl) -> (match List.find (function Proc(g,_,_,_,_,_) -> g = f | Constr _ -> f = "constructor") fdl with
    | Proc(_,_,b,_,_,_) | Constr(_,b,_) -> b)

let%test "test_parse_modifier_1" =
  fun_body
    "contract C { uint x; modifier m(uint v) { require(v > 0); _; } function f(uint n) public m(n) { x = n; } }" "f"
  = Block([], Seq(Decl { ty = VarT(UintBT); name = "m$0$v" },
               Seq(Assign("m$0$v", Var "n"),
                   Seq(Req(Gt(Var "m$0$v", IntConst (Z.of_int 0))), Block([], Assign("x", Var "n"))))))

(* without parameters; modifiers are applied from left to right *)
let%test "test_parse_modifier_2" =
  fun_body
    "contract C { uint x; modifier a { x = 1; _; } modifier b() { _; x = 2; } function f() public a b() { x = 3; } }" "f"
  = Seq(Assign("x", IntConst (Z.of_int 1)), Seq(Block([], Assign("x", IntConst (Z.of_int 3))), Assign("x", IntConst (Z.of_int 2))))

(* modifiers can be declared after their use, and state variables after functions *)
let%test "test_parse_modifier_3" = test_parse
  "contract C {
      constructor() m { }
      function f() m external payable { }
      modifier m { _; }
      uint x;
      function g() public view m returns (uint) { return x; }
      receive() external m payable { }
      fallback() m external { }
  }"
  true

let%test "test_parse_modifier_4" = test_parse
  "contract C { function f() public m { } }"
  false (* undeclared modifier *)

let%test "test_parse_modifier_5" = test_parse
  "contract C { modifier m(uint v) { _; } function f() public m { } }"
  false (* wrong number of arguments *)

let%test "test_parse_modifier_6" = test_parse
  "contract C { modifier m { _; } modifier m { _; } function f() public m { } }"
  false (* duplicate modifier *)

let%test "test_parse_modifier_7" = test_parse
  "contract C { function f() public { _; } }"
  false (* _ outside modifiers *)

let%test "test_parse_modifier_8" = test_parse
  "contract C { uint x; modifier m { _; x = 1; } function f() public m returns (uint) { return 1; } }"
  false (* return in a function whose modifier has code after _ *)

let%test "test_parse_modifier_9" = test_parse
  "contract C { uint x; modifier m { x = 1; if (x > 0) { _; } } function f() public m returns (uint) { return 1; } }"
  true (* _ in tail position *)

let%test "test_parse_modifier_10" = test_parse
  "contract C { uint x; modifier m { require(x > 0); _; } function f(uint x) public m { } }"
  false (* the parameter x shadows the state variable x used by the modifier *)

let%test "test_parse_modifier_11" = test_parse
  "contract C { modifier m(uint x) { require(x > 0); _; } function f(uint x) public m(x) { } }"
  true (* the modifier parameter x is renamed *)

let%test "test_parse_modifier_12" = test_parse
  "contract C { modifier m { _; } function f() m { } }"
  false (* missing visibility *)

let%test "test_parse_modifier_13" = test_parse
  "contract C { modifier m { _; } function f() public pure view m { } }"
  false (* multiple mutability specifiers *)

let%test "test_parse_modifier_14" = test_parse
  "contract C { modifier m { _; } constructor() public m { } }"
  false (* visibility of constructors *)

let%test "test_parse_modifier_15" = test_parse
  "contract C { modifier m { _; _; } function f() public m returns (uint) { return 1; } }"
  false (* return with multiple placeholders *)

(********************************************************************************
 destructuring assignments and declarations
 ********************************************************************************)

let%test "test_parse_decons_1" = test_parse_cmd
  "(y, z) = this.f();"
  (Decons([Some "y"; Some "z"], FunCall(This, "f", IntConst (Z.of_int 0), [])))

let%test "test_parse_decons_2" = test_parse_cmd
  "(, z, ) = c.f(1);"
  (Decons([None; Some "z"; None], FunCall(Var "c", "f", IntConst (Z.of_int 0), [IntConst (Z.of_int 1)])))

let%test "test_parse_decons_3" = test_parse_cmd
  "(int y, bool z) = this.f();"
  (Block([{ ty = VarT(IntBT); name = "y" }; { ty = VarT(BoolBT); name = "z" }],
    Decons([Some "y"; Some "z"], FunCall(This, "f", IntConst (Z.of_int 0), []))))

let%test "test_parse_decons_4" = test_parse_cmd
  "(, uint z) = this.f();"
  (Block([{ ty = VarT(UintBT); name = "z" }],
    Decons([None; Some "z"], FunCall(This, "f", IntConst (Z.of_int 0), []))))

(* declarations and assignments cannot be mixed *)
let%test "test_parse_decons_5" =
  (try let _ = parse_cmd "(int y, z) = this.f();" in false with _ -> true)
