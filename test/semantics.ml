open TinysolLib.Ast
open TinysolLib.Sysstate       
open TinysolLib.Utils
open TinysolLib.Main

(********************************************************************************
 test_exec_cmd : (command, n_steps, variable, expected value after n_steps)
 Step-by-step tests: they check the state after exactly n_steps small steps
 ********************************************************************************)

let test_exec_cmd (c,n_steps,var,exp_val) =
  c
  |> parse_cmd
  |> blockify_cmd (* TODO: enumify? *)
  |> fun c -> exec_cmd_steps n_steps c (push_callstack {callee="0xC"; callee_fun = Constr([], Skip, NonPayable); locals=[];} init_sysstate)
  |> fun t -> match t with
  | St st -> Option.get (lookup_var var st) = exp_val
  | CmdSt(_,st) -> Option.get (lookup_var var st) = exp_val
  | Reverted _ -> false
  | Returned _ -> false

let%test "test_exec_cmd_1" = test_exec_cmd
  ("{ int x; x=51; skip; }", 2, "x", Int (Z.of_int 51))  

let%test "test_exec_cmd_2" = test_exec_cmd
  ("{ int x; x=51; x=x+1; skip; }", 5, "x", Int (Z.of_int 52))  

let%test "test_exec_cmd_3" = test_exec_cmd
  ("{ int x; x=51; { int x; x=42; } x=x+1; skip; }", 7, "x", Int (Z.of_int 52))  

let%test "test_exec_cmd_4" = test_exec_cmd
  ("{ int x; x=51; { int x; x=42; skip; skip; skip; } x=x+1; skip; }", 5, "x", Int (Z.of_int 42))  

let%test "test_exec_cmd_5" = test_exec_cmd
  ("{ int x; x=51; { int x; x=x+1; skip; skip; skip; } x=x+1; skip; }", 6, "x", Int (Z.of_int 1))  

let%test "test_exec_cmd_6" = test_exec_cmd
  ("{ int x; x=51; { int x; x=1; } { int x; x=x+3; } x=x+5; skip; }", 11, "x", Int (Z.of_int 56))  

let%test "test_exec_cmd_7" = test_exec_cmd
  ("{ int x; x=51; { int y; y=x+1; skip; } { x = 0; } x=x+5; skip; }", 12, "x", Int (Z.of_int 5))  

let%test "test_exec_cmd_8" = test_exec_cmd
  ("{ int x; x=51; { int y; y=x+1; skip; } { int x; x = 0; } x=x+5; skip; }", 12, "x", Int (Z.of_int 56))  

let%test "test_exec_cmd_9" = test_exec_cmd
  ("{ bool b; b = 2==2; skip; }", 3, "b", Bool true)  

let%test "test_exec_cmd_10" = test_exec_cmd
  ("{ int x; if (x==0) x=1; else x=2; skip; }", 5, "x", Int (Z.of_int 1))  

let%test "test_exec_cmd_11" = test_exec_cmd
  ("{ int x; if (x>0) x=1; else x=2; skip; }", 5, "x", Int (Z.of_int 2))  

let%test "test_exec_cmd_12" = test_exec_cmd
  ("{ int x; bool b; if (b) x=2; else b=true; skip; }", 2, "x", Int (Z.of_int 0))  

let%test "test_exec_cmd_13" = test_exec_cmd
  ("{ int x; uint y; y=5; x = (y>5)?2:3; skip; }", 6, "x", Int (Z.of_int 3))  

let%test "test_exec_cmd_14" = test_exec_cmd
  ("{ int x; uint y; y=5; x = (y<=5)?2:3; skip; }", 6, "x", Int (Z.of_int 2))  

let%test "test_exec_cmd_15" = test_exec_cmd
  ("{ int x; uint y; y=5; x = (y<=(x==0)?5:4)?2:3; skip; }", 9, "x", Int (Z.of_int 2))  

let%test "test_exec_cmd_16" = test_exec_cmd
  ("{ int x; uint y; y=5; x = (y<=(x!=0)?5:4)?2:3; skip; }", 9, "x", Int (Z.of_int 3))  

let%test "test_exec_cmd_17" = test_exec_cmd
  ("{ int x; uint y1; int y0; y1=5; y0=8; x = (true)?int(y1):y0; skip; }", 7, "x", Int (Z.of_int 5))  

let%test "test_exec_cmd_18" = test_exec_cmd
  ("{ uint x; uint y; y = 6; x = (y>5)?uint(y):1 + 3; skip; }", 8, "x", Uint (Z.of_int 6)) 

let%test "test_exec_cmd_19" = test_exec_cmd
  ("{ uint x; x=1; { int x; x=x+1; { int x; x=x+2; } x=x+3; } x=x+4; skip; }", 16, "x", Uint (Z.of_int 5)) 

(********************************************************************************
 test_exec_tx : 
 - src: the contract that will be deployed for testing,
 - txl: a list of transactions that will be executed
 - els: a list of assertions expected to be true
 ********************************************************************************)

let test_exec_tx (src: string) (txl: string list) (els : string list) =
  let txl = List.map parse_transaction txl in
  init_sysstate
  |> faucet "0xA" (Z.of_int 100)
  |> faucet "0xB" (Z.of_int 100)
  |> deploy_contract { txsender="0xA"; txto="0xC"; txfun="constructor"; txargs=[]; txvalue=Z.of_int 0; } src 
  |> exec_tx_list txl 
  |> fun st -> List.map (fun x -> x |> parse_expr |> eval_expr 
      { st with callstack = [{ callee = "0xC"; callee_fun = Constr([], Skip, NonPayable); locals = []}] } ) els 
  |> List.for_all (fun v -> v = Bool true)

let c1 = "contract C {
    int x;
    bool b;
  
    function g() public { 
        if (b) x = x+1;
        else b=true;
    }
}"

let%test "test_if_else_1" = test_exec_tx
  c1
  ["0xA:0xC.g()"] 
  ["x==0"; "b"]

let%test "test_if_else_2" = test_exec_tx
  c1
  ["0xA:0xC.g()"; "0xA:0xC.g()"] 
  ["x==1"; "b"]

let%test "test_if_else_3" = test_exec_tx
  c1
  ["0xA:0xC.g()"; "0xA:0xC.g()"; "0xA:0xC.g()"] 
  ["x==2"; "b"]


let c2 = "contract C {
    int x;
    address owner;
  
    constructor() { owner = msg.sender; }

    function f() public { 
        require(msg.sender == owner);
        x = x+1;
    }
}"

let%test "test_require_1" = test_exec_tx
  c2
  ["0xA:0xC.f()"] 
  ["x==1"; "owner==\"0xA\""]  

let%test "test_require_2" = test_exec_tx
  c2
  ["0xA:0xC.f()"; "0xB:0xC.f()"; "0xA:0xC.f()"] 
  ["x==2"; "owner==\"0xA\""]

let c3 = "contract C {
    int x;
  
    function f() public payable { 
        require(msg.value > 0);
        x = x+1;
    }
}"

let%test "test_require_3" = test_exec_tx
  c3
  ["0xA:0xC.f()"] 
  ["x==0"; "this.balance==0"]

let%test "test_require_4" = test_exec_tx
  c3
  ["0xA:0xC.f{value : 3}()"] 
  ["x==1"; "this.balance==3"]


let c4 = "contract C {
    int x;
  
    function f() public payable { 
        x = x+1;
        require(x > 0 && msg.value > 0);
    }
}"

let%test "test_require_5" = test_exec_tx
  c4
  ["0xA:0xC.f()"] 
  ["x==0"; "this.balance==0"]

let%test "test_require_6" = test_exec_tx
  c4
  ["0xA:0xC.f{value : 3}()"] 
  ["x==1"; "this.balance==3"]


let%test "test_arith_1" = test_exec_tx
  "contract C {
      int x;
      int y;
      function f(int x) public { int x; y=x; x=3; }
      function g(int y) public { x=y; y=-1; }
  }"
  ["0xA:0xC.g(1)"; "0xA:0xC.f(2)"] 
  ["x==1"; "y==0"]

let%test "test_arith_2" = test_exec_tx
  "contract C {
      bool b;
      function f(int x, int y) public { b = x<y; }
  }"
  ["0xA:0xC.f(3,4)"] 
  ["b==true"]

let%test "test_arith_3" = test_exec_tx
  "contract C {
      bool b;
      function f(int x, int y) public { b = x<y; }
  }"
  ["0xA:0xC.f(3,2)"] 
  ["b==false"]

let%test "test_arith_4" = test_exec_tx
  "contract C {
      int y;
      function f(int x) public { y = 2*(x+1)-1 + (-2); }
  }"
  ["0xA:0xC.f(3)"] 
  ["y==5"]

let%test "test_arith_5" = test_exec_tx
  "contract C {
      uint x;
      function f(int y) public { x=7; x = uint(y)-1; }
  }"
  ["0xA:0xC.f(3)"; "0xA:0xC.f(0)"] 
  ["x==2"]

let%test "test_arith_6" = test_exec_tx
  "contract C {
      uint x;
      function f(uint y,uint z) public { x = (y-1)+z; }
  }"
  ["0xA:0xC.f(1,2)"] 
  ["x==2"]

let%test "test_arith_7" = test_exec_tx
  "contract C {
      uint x;
      function f(uint y,uint z) public { x = (y-1)+z; }
  }"
  ["0xA:0xC.f(0,3)"] 
  ["x==0"]

let%test "test_mapping_1" = test_exec_tx
  "contract C {
      mapping (uint => uint) m;
      uint x;
      function g(int k) public { x= (m[k]==0)?1:2; }
  }"
  ["0xA:0xC.g(0)"] 
  ["x==1"]

let%test "test_mapping_2" = test_exec_tx
  "contract C {
      mapping (address => uint) m;
      uint x;
      function f(address a, uint n) public { m[a] = n; }
  }"
  ["0xA:0xC.f(\"0xA\",1)"; "0xA:0xC.f(\"0xB\",2)"; "0xA:0xC.f(\"0xA\",3)"] 
  ["m[\"0xA\"]==3"; "m[\"0xB\"]==2"]

let%test "test_mapping_3" = test_exec_tx
  "contract C {
      mapping (int => int) m;
      int x;
      function f(int k, int v) public { m[k] = v; }
      function g(int k) public { x = m[k]; }
  }"
  ["0xA:0xC.f(0,1)"; "0xA:0xC.g(0)"] 
  ["x==1"]

let%test "test_mapping_4" = test_exec_tx
  "contract C {
      mapping (uint => uint) m1;
      mapping (uint => uint) m2;
      function f(uint k, uint v) public { m1[k] = v; }
      function g(uint k, uint v) public { m2[m1[k]] = m1[m2[0]+v]; }
  }"
  ["0xA:0xC.f(1,2)"; "0xA:0xC.g(1,1)"] 
  ["m2[2]==2"]

let%test "test_mapping_5" = test_exec_tx
  "contract C {
      mapping (uint => uint) m;
      function f(uint k) public { m[m[k]] = m[k]+1; }
  }"
  ["0xA:0xC.f(0)"; "0xA:0xC.f(0)"] 
  ["m[0]==1"; "m[1]==2"]

let%test "test_enum_1" = test_exec_tx
  "contract C { enum State {IDLE,REQ} State s; function f() public { s = State.REQ; } }"
  ["0xA:0xC.f()"] 
  ["s==State.REQ"]

let%test "test_enum_2" = test_exec_tx
  "contract C { enum State {IDLE,REQ} State s; function f() public { s = State(1); } }"
  ["0xA:0xC.f()"] 
  ["s==State.REQ"]

let%test "test_enum_3" = test_exec_tx
  "contract C { enum State {IDLE,REQ} State s; function f() public { s = State(2); } }"
  ["0xA:0xC.f()"] 
  ["s==State.IDLE"]

let%test "test_enum_4" = test_exec_tx
  "contract C { 
    enum State {Q0,Q1} 
    State s;
    function f(int y) public { if (s==State(y)) s=State.Q1; else s=State.Q0; } 
  }"
  ["0xA:0xC.f(0)"] 
  ["s==State.Q1"]

let%test "test_enum_5" = test_exec_tx
  "contract C { 
    enum State {Q0,Q1} 
    State s;
    function f(int y) public { int q; q = (y==0)?1:0; if (s==State(y)) s=State(q); } 
  }"
  ["0xA:0xC.f(0)"; "0xA:0xC.f(1)"; "0xA:0xC.f(2)"] 
  ["s==State.Q0"]

let%test "test_enum_6" = test_exec_tx
  "contract C { 
    enum State {Q0,Q1} 
    State s;
    function f(int y) public { int q; q = (y==0)?1:0; if (s==State(y)) s=State(q); } 
  }"
  ["0xA:0xC.f(0)"; "0xA:0xC.f(1)"; "0xA:0xC.f(2)"; "0xA:0xC.f(0)"] 
  ["s==State.Q1"]

let%test "test_block_1" = test_exec_tx
  "contract C {
    uint y;
    function f() public { 
      uint x; x=1; { int x; x=x+1; { int x; x=x+2; } x=x+3; } x=x+4; y=x;
    }
  }"
  ["0xA:0xC.f()"] 
  ["y==5"]

let%test "test_block_2" = test_exec_tx
  "contract C {
    uint x;
    uint y;
    uint z;
    constructor() { x=100; y=200; }
    function f(uint y) public { 
      uint x; x=1; z=x; { int x; x=x+1; { int x; x=x+2; } x=x+3; z=z+uint(x); } x=x+4; y=x;
    }
  }"
  ["0xA:0xC.f(1)"] 
  ["x==100 && y==200 && z==5"]

let test_exec_constructor (src: string) (value: int) (args: exprval list) (els : string list) =
  init_sysstate
  |> faucet "0xA" (Z.of_int 100)
  |> deploy_contract { txsender="0xA"; txto="0xC"; txfun="constructor"; txargs=args; txvalue=Z.of_int value; } src 
  |> fun st -> List.map (fun x -> x |> parse_expr |> eval_expr 
      { st with callstack = [{ callee = "0xC"; callee_fun = Constr([], Skip, NonPayable); locals = []}] } ) els 
  |> List.for_all (fun v -> v = Bool true)

let%test "test_constructor_1" = test_exec_constructor
  "contract C { 
    uint x; 
    constructor() { x+=1; } 
  }"
  0 [] 
  ["x==1"]

let%test "test_constructor_2" = test_exec_constructor
  "contract C { 
    uint x; 
    constructor() { require(msg.sender == \"0xA\"); x = 1; } 
  }"
  0 [] 
  ["x==1"]

let%test "test_constructor_3" = test_exec_constructor
  "contract C { 
    uint x; 
    constructor() payable { if (msg.sender != \"0xA\") x = 1; else x = 3; } 
  }"
  1 [] 
  ["x==3"]

let%test "test_constructor_4" = test_exec_constructor
  "contract C { 
    uint x; 
    constructor() payable { require(msg.value >= 0); x = 1; } 
  }"
  1 [] 
  ["x==1"]

let%test "test_constructor_5" = test_exec_constructor
  "contract C { 
    uint x; 
    constructor() payable { x += msg.value; } 
  }"
  3 [] 
  ["x==3"]

let%test "test_constructor_6" = test_exec_constructor
  "contract C { 
    uint x; 
    constructor(uint _x) payable { x = _x; } 
  }"
  0 [Uint (Z.of_int 3)] 
  ["x==3"]

let%test "test_constructor_7" = test_exec_constructor
  "contract C { 
    uint x; 
    constructor(uint y, int z) payable { x = y + uint(z); } 
  }"
  0 [Uint (Z.of_int 2); Int (Z.of_int 1)] 
  ["x==3"]


(********************************************************************************
 test_exec_fun : 
 - src1, src2: the contracts that will be deployed for testing,
 - txl: a list of transactions that will be executed
 - els: a list of (contract,assertions) expected to be true
 ********************************************************************************)

let test_exec_fun (src1: string) (src2: string) (txl : string list) (els : (addr * string) list) =
  let txl = List.map parse_transaction txl in
  init_sysstate
  |> faucet "0xA" (Z.of_int 200)
  |> faucet "0xB" (Z.of_int 100)
  |> deploy_contract { txsender="0xA"; txto="0xC"; txfun="constructor"; txargs=[]; txvalue=Z.of_int 0; } src1 
  |> deploy_contract { txsender="0xA"; txto="0xD"; txfun="constructor"; txargs=[]; txvalue=Z.of_int 100; } src2 
  |> exec_tx_list txl 
  |> fun st -> List.map (fun (a,x) -> x |> parse_expr |> eval_expr 
    { st with callstack = [ { callee = a; callee_fun = Constr([], Skip, NonPayable); locals = [] } ] }) els 
  |> List.for_all (fun v -> v = Bool true)

let%test "test_proc_1" = test_exec_fun
  "contract C { uint x; function f() public { x+=1;} }"
  "contract D { C c; uint x; constructor() payable { c = \"0xC\"; } function g() public { c.f(); } }"
  ["0xA:0xD.g()"] 
  [("0xC","x==1"); ("0xD","x==0")]

let%test "test_proc_2" = test_exec_fun
  "contract C { uint x; function f() public { x+=1;} }"
  "contract D { C c; uint x; constructor() payable { c = \"0xC\"; } function g() public { c.f(); } }"
  ["0xA:0xD.g()"; "0xA:0xD.g()"] 
  [("0xC","x==2"); ("0xD","x==0")]

let%test "test_proc_3" = test_exec_fun
  "contract C { uint x; function f() public { x+=1; require(x==0); } }"
  "contract D { C c; uint x; constructor() payable { c = \"0xC\"; } function g() public { x=2; c.f(); } }"
  ["0xA:0xD.g()"] 
  [("0xC","x==0"); ("0xD","x==0")]

let%test "test_proc_4" = test_exec_fun
  "contract C { uint x; function f(uint n) public { x+=n; } }"
  "contract D { C c; constructor() payable { c = \"0xC\"; } function g() public { c.f(1); } }"
  ["0xA:0xD.g()"] 
  [("0xC","x==1")]

let%test "test_proc_5" = test_exec_fun
  "contract C { uint x; function f(uint n) public { x+=n; } }"
  "contract D { C c; constructor() payable { c = \"0xC\"; } function g() public { c.f(1); } }"
  ["0xA:0xD.g()"; "0xA:0xD.g()"] 
  [("0xC","x==2")]

let%test "test_proc_6" = test_exec_fun
  "contract C { function f() public payable { require(msg.value > 0); } }"
  "contract D { C c; constructor() payable { c = \"0xC\"; } function g() public { c.f{value:1}(); } }"
  ["0xA:0xD.g()"; "0xA:0xD.g()"] 
  [("0xC","this.balance==2"); ("0xD","this.balance==98")]

let%test "test_proc_7" = test_exec_fun
  "contract C { uint x; function f(uint n1, uint n2) public { x+=n1+n2; } }"
  "contract D { C c; constructor() payable { c = \"0xC\"; } function g() public { c.f(1+2,3+4); } }"
  ["0xA:0xD.g()"] 
  [("0xC","x==10")]

let%test "test_proc_8" = test_exec_fun
  "contract C {  
      function f() public payable { }
      function g(uint amt) public { msg.sender.transfer(amt); } 
  }"
  "contract D { 
      C c; uint x; 
      constructor() payable { c = \"0xC\"; } 
      function dp(uint amt) public { c.f{value:amt}(); }
      function wd(uint amt) public { c.g(amt); } 
  }"
  ["0xA:0xD.dp(10)"] 
  [("0xC","this.balance==10"); ("0xD","this.balance==90")]

let%test "test_proc_9" = test_exec_fun
  "contract C {  
      function f() public payable { }
      function g(uint amt) public { msg.sender.transfer(amt); } 
  }"
  "contract D { 
      C c; uint x; 
      constructor() payable { c = \"0xC\"; } 
      function dp(uint amt) public { c.f{value:amt}(); }
      function wd(uint amt) public { c.g(amt); } 
      receive() external payable { }
  }"
  ["0xA:0xD.dp(10)"; "0xA:0xD.wd(5)"] 
  [("0xC","this.balance==5"); ("0xD","this.balance==95")]

let%test "test_fun_1" = test_exec_fun
  "contract C { function f() public returns(int) { return(1); } }"
  "contract D { C c; uint x; constructor() payable { c = \"0xC\"; } function g() public { x = c.f(); } }"
  ["0xA:0xD.g()"] 
  [("0xD","x==1")]

let%test "test_fun_2" = test_exec_fun
  "contract C { function f() public returns(int) { return(1+2+3+4);} }"
  "contract D { C c; uint x; constructor() payable { c = \"0xC\"; } function g() public { x = c.f(); } }"
  ["0xA:0xD.g()"] 
  [("0xD","x==10")]

let%test "test_fun_3" = test_exec_fun
  "contract C { uint y; function f() public returns(int) { y=5; return(1);} }"
  "contract D { C c; uint x; constructor() payable { c = \"0xC\"; } function g() public { x = c.f(); } }"
  ["0xA:0xD.g()"] 
  [("0xC","y==5"); ("0xD","x==1")]

let%test "test_fun_3" = test_exec_fun
  "contract C { uint y; function f() public returns(int) { y=123; return(y+1);} }"
  "contract D { C c; uint x; constructor() payable { c = \"0xC\"; } function g() public { x = c.f(); } }"
  ["0xA:0xD.g()"] 
  [("0xC","y==123"); ("0xD","x==124")]

let%test "test_fun_4" = test_exec_fun
  "contract C { uint y; function f() public payable returns(int) { y=8; return(y+1);} }"
  "contract D { C c; uint x; constructor() payable { c = \"0xC\"; } function g() public { x = c.f{value:1}(); } }"
  ["0xA:0xD.g()"] 
  [("0xC","y==8 && this.balance==1"); ("0xD","x==9 && this.balance==99")]

let%test "test_fun_5" = test_exec_fun
  "contract C { uint y; function f(int z) public payable returns(int) { y=uint(z)+1; return(z+1+int(msg.value));} }"
  "contract D { C c; uint x; constructor() payable { c = \"0xC\"; } function g() public { x = uint(c.f{value:2}(1)); } }"
  ["0xA:0xD.g()"] 
  [("0xC","y==2 && this.balance==2"); ("0xD","x==4 && this.balance==98")]

let%test "test_fun_6" = test_exec_fun
  "contract C { D d; uint y; constructor() payable { d = \"0xD\"; } 
      function f() public returns(int) { y = d.h(); return(y+1); } }"
  "contract D { C c; uint x; constructor() payable { c = \"0xC\"; } 
      function g() public { x = c.f()+1; }
      function h() public returns(int) { return (1+1); } }"
  ["0xA:0xD.g()"] 
  [("0xC","y==2"); ("0xD","x==4")]

let%test "test_fun_7" = test_exec_fun
  "contract C { uint y; constructor() payable { } 
      function f(uint x1, uint x2, uint x3) public returns(uint) { y = x1+x2+x3; return(2*y); } 
  }"
  "contract D { C c; uint x; constructor() payable { c = \"0xC\"; } 
      function g() public { x = c.f(1+1,1+1+1,1+1+1+1); }
  }"
  ["0xA:0xD.g()"] 
  [("0xC","y==9"); ("0xD","x==18")]

let%test "test_fun_8" = test_exec_fun
  "contract C { int y; constructor() payable { y=1; } 
      function f(int y) public returns(int) { return(2*y); } 
  }"
  "contract D { C c; int x; constructor() payable { c = \"0xC\"; } 
      function g() public { x = c.f(2); }
  }"
  ["0xA:0xD.g()"] 
  [("0xC","y==1"); ("0xD","x==4")]

let%test "test_fun_9" = test_exec_fun
  "contract C { int y; constructor() payable { y=1; } 
      function f(int z) public returns(int) { if (z>0) return(z+y); else return(-z+y); } 
  }"
  "contract D { C c; uint x; constructor() payable { c = \"0xC\"; } 
      function g() public { x = uint(c.f(-2)); }
  }"
  ["0xA:0xD.g()"] 
  [("0xC","y==1"); ("0xD","x==3")]


let%test "test_fun_10" = test_exec_fun
  "contract C { constructor() payable { } 
      function f() public returns(int) { { return(2); } } 
  }"
  "contract D { C c; uint x; constructor() payable { c = \"0xC\"; } 
      function g() public { x = c.f(); }
  }"
  ["0xA:0xD.g()"] 
  [("0xD","x==2")]

let%test "test_fun_11" = test_exec_fun
  "contract C { int y; constructor() payable { y=5; } 
      function f() public returns(int) { if (msg.sender==\"0xD\") { int z; z=y; y=2; return(z); } else return(-1); } 
  }"
  "contract D { C c; int x; constructor() payable { c = \"0xC\"; } 
      function g() public { x = c.f(); }
  }"
  ["0xA:0xD.g()"] 
  [("0xC","y==2"); ("0xD","x==5")]

let%test "test_fun_12" = test_exec_fun
  "contract C { uint x; constructor() payable { x=5; } 
      function f() public { x=7; } 
  }"
  "contract D { C c; uint y; constructor() payable { c = \"0xC\"; } 
      function g() public { { uint x; x=1; c.f(); y=x; } }
  }"
  ["0xA:0xD.g()"] 
  [("0xC","x==7"); ("0xD","y==1")]

let%test "test_fun_13" = test_exec_fun
  "contract C { D d; uint x; constructor() payable { d = \"0xD\"; x=5; } 
      function f() public { x = d.h(); } 
  }"
  "contract D { C c; int y; constructor() payable { c = \"0xC\"; } 
      function g() public { { int x; x=1; c.f(); y=x; } }
      function h() public returns(uint) { return 7; }
  }"
  ["0xA:0xD.g()"] 
  [("0xC","x==7"); ("0xD","y==1")]

let%test "test_fun_14" = test_exec_fun
  "contract C { D d; uint x; constructor() payable { d = \"0xD\"; x=5; } 
      function f() public { x=d.h(); } 
  }"
  "contract D { C c; int y; constructor() payable { c = \"0xC\"; } 
      function g() public { { int x; x=1; c.f(); y=x; } }
      function h() public returns(uint) { return this.k()+1; }
      function k() public returns(uint) { return 6; }
  }"
  ["0xA:0xD.g()"] 
  [("0xC","x==7"); ("0xD","y==1")]

let%test "test_fun_15" = test_exec_fun
  "contract C { 
      function fact(uint n) public returns(uint) { return (n==0) ? 1 : (n * this.fact(n-1)); } 
  }"
  "contract D { C c; uint y; constructor() payable { c = \"0xC\"; } 
      function g(int x) public { y = c.fact(x); }
  }"
  ["0xA:0xD.g(4)"] 
  [("0xD","y==24")]

let%test "test_fun_16" = test_exec_fun
  "contract C { D d; constructor() payable { d = \"0xD\"; } 
      function f(int x) public returns(uint) { return 1 + (x==0) ? 0 : d.g(x-1); } 
  }"
  "contract D { C c; uint y; constructor() payable { c = \"0xC\"; } 
      function g(int x) public returns(uint) { if (x==0) return 0; else return 1 + c.f(x-1); }
      function h(int x) public { y = this.g(x); }
  }"
  ["0xA:0xD.h(3)"] 
  [("0xD","y==4")]

let%test "test_fun_17" = test_exec_fun
  "contract C { D d; uint y; constructor() payable { d = \"0xD\"; } 
      function f(int x) public { y=3; d.h(x); } 
  }"
  "contract D { C c; uint y; constructor() payable { c = \"0xC\"; } 
      function g(int x) public { c.f(x); }
      function h(int x) public { require(x==0 || msg.sender != c); y=4; }
  }"
  ["0xA:0xD.g(0)"] 
  [("0xC","y==3"); ("0xD","y==4")]

let%test "test_fun_18" = test_exec_fun
  "contract C { D d; uint y; constructor() payable { d = \"0xD\"; } 
      function f(int x) public { y=3; d.h(x); } 
  }"
  "contract D { C c; uint y; constructor() payable { c = \"0xC\"; } 
      function g(int x) public { c.f(x); }
      function h(int x) public { require(x==0 || msg.sender != c); y=4; }
  }"
  ["0xA:0xD.g(1)"] 
  [("0xC","y==0"); ("0xD","y==0")]

let%test "test_fun_19" = test_exec_fun
  "contract C { D d; uint y; constructor() payable { d = \"0xD\"; } 
      function f() public { y=y+1; return (y-1); }      
  }"
  "contract D { C c; uint y; constructor() payable { c = \"0xC\"; } 
      function g(int x) public { require(c.f() != 0); y=4; }
  }"
  ["0xA:0xD.g(1)"] 
  [("0xC","y==0"); ("0xD","y==0")]

let%test "test_fun_20" = test_exec_fun
  "contract C { D d; constructor() payable { d = \"0xD\"; } 
      function f() public payable { if (address(d).balance>0) d.g(); }
  }"
  "contract D { C c; uint y; constructor() payable { c = \"0xC\"; } 
      function g() public { c.f{value : 1}(); }
  }"
  ["0xA:0xD.g()"] 
  [("0xC","this.balance==100"); ("0xD","this.balance==0")]


(********************************************************************************
 * Shortcut semantics
 ********************************************************************************)

let%test "test_shortcut_1" = test_exec_tx
  "contract C {  
      uint x;
      function f() public { if (x==1 || this.g()==1) x+=1; else x=5; }
      function g() public returns(uint) { require(x==0); return 1; } 
  }"
  ["0xA:0xC.f()"] 
  [("x==1");]

let%test "test_shortcut_2" = test_exec_tx
  "contract C {  
      uint x;
      function f() public { if (x==1 || this.g()==1) x+=1; else x=5; }
      function g() public returns(uint) { require(x==0); return 1; } 
  }"
  ["0xA:0xC.f()"; "0xA:0xC.f()"] 
  [("x==2");]

let%test "test_shortcut_3" = test_exec_tx
  "contract C {  
      uint x;
      function f() public { if (x==0 && this.g()==1) x=1; else x=5; }
      function g() public returns(uint) { require(x==0); return 1; }
  }"
  ["0xA:0xC.f()"] 
  [("x==1");]

let%test "test_shortcut_4" = test_exec_tx
  "contract C {  
      uint x;
      function f() public { if (x==0 && this.g()==1) x=1; else x=5; }
      function g() public returns(uint) { require(x==0); return 1; }
  }"
  ["0xA:0xC.f()"; "0xA:0xC.f()"] 
  [("x==5");]

let%test "test_shortcut_5" = test_exec_tx
  "contract C {  
      uint x;
      function f() public { if (x==0 || this.g()==1) x+=1; else x+=2; }
      function g() public returns(uint) { require(false); x=10; return 1;} 
  }"
  ["0xA:0xC.f()"] 
  [("x==1");]

let%test "test_shortcut_6" = test_exec_tx
  "contract C {  
      uint x;
      function f() public { if (false || this.g()==1) x+=1; else x+=2; }
      function g() public returns(uint) {x=10; return 1;} 
  }"
  ["0xA:0xC.f()"] 
  [("x==11");]

let%test "test_shortcut_7" = test_exec_tx
  "contract C {  
      uint x;
      function f() public { if (false || this.g()==0) x+=1; else x+=2; }
      function g() public returns(uint) {x=10; return 1;} 
  }"
  ["0xA:0xC.f()"] 
  [("x==12");]

  let%test "test_shortcut_8" = test_exec_tx
  "contract C {
      uint x;
      uint y;
      function f() public { 
          x = 1;
          if (x==1 || this.g()==5) { x = x + 1; }
      }
      function g() public returns(uint) { 
          y = y + 1;
          return 5; 
      }
  }"
  ["0xA:0xC.f()"]
  ["x==2"; "y==0"]

  let%test "test_shortcut_9" = test_exec_tx
  "contract C {
      uint x;
      uint y;
      function f() public { 
          x = 1;
          if (x==2 || this.g()==5) { x = x + 1; }
      }
      function g() public returns(uint) { 
          y = y + 1;
          return 5; 
      }
  }"
  ["0xA:0xC.f()"]
  ["x==2"; "y==1"]

let%test "test_shortcut_10" = test_exec_tx
  "contract C {  
      uint x;
      function f() public { if (false && this.g()==0) x+=1; else x+=2; }
      function g() public returns(uint) {x=10; return 1;} 
  }"
  ["0xA:0xC.f()"] 
  [("x==2");]

let%test "test_shortcut_11" = test_exec_tx
  "contract C {  
      uint x;
      function f() public { if (true && this.g()==0) x+=1; else x+=2; }
      function g() public returns(uint) {x=10; return 1;} 
  }"
  ["0xA:0xC.f()"] 
  [("x==12");]

let%test "test_shortcut_12" = test_exec_tx
  "contract C {  
      uint x;
      function f() public { if (true && this.g()==1) x+=1; else x+=2; }
      function g() public returns(uint) {x=10; return 1;} 
  }"
  ["0xA:0xC.f()"] 
  [("x==11");]

let%test "test_shortcut_13" = test_exec_tx
  "contract C {
      uint x;
      uint y;
      function f() public { 
        x = 1;
        if (x==3 && this.g()==5) { x = x + 1; }
      }
      function g() public returns(uint) { 
        y = y + 1;
        return 5; 
      }
  }"
  ["0xA:0xC.f()"]
  ["x==1"; "y==0"]

  let%test "test_shortcut_14" = test_exec_tx
  "contract C {
      uint x;
      uint y;
      function f() public { 
        x = 1;
        if (x==1 && this.g()==5) { x = x + 1; } //(x = 1+1)
      }
      function g() public returns(uint) { 
        y = y + 1;
        return 5; 
      }
  }"
  ["0xA:0xC.f()"]
  ["x==2"; "y==1"]

let%test "test_shortcut_15" = test_exec_tx
  "contract C {  
      uint x;
      function add10000() public returns(bool) { x+=16; return true; }
      function add01000() public returns(bool) { x+=8; return true; }
      function add00100() public returns(bool) { x+=4; return true; }
      function f() public {x=0; if (this.add10000() || this.add01000() || this.add00100()) x+=2; else x+=1;} 
  }"
  ["0xA:0xC.f()"]
  [("x==18")]

let%test "test_shortcut_16" = test_exec_tx
  "contract C {  
      uint x;
      function add10000() public returns(bool) { x+=16; return false; }
      function add01000() public returns(bool) { x+=8; return true; }
      function add00100() public returns(bool) { x+=4; return true; }
      function f() public {x=0; if (this.add10000() || this.add01000() || this.add00100()) x+=2; else x+=1;} 
  }"
  ["0xA:0xC.f()"]
  [("x==26")]

let%test "test_shortcut_17" = test_exec_tx
  "contract C {  
      uint x;
      function add10000() public returns(bool) { x+=16; return false; }
      function add01000() public returns(bool) { x+=8; return false; }
      function add00100() public returns(bool) { x+=4; return true; }
      function f() public {x=0; if (this.add10000() || this.add01000() || this.add00100()) x+=2; else x+=1;} 
  }"
  ["0xA:0xC.f()"]
  [("x==30")]

let%test "test_shortcut_18" = test_exec_tx
  "contract C {  
      uint x;
      function add10000() public returns(bool) { x+=16; return false; }
      function add01000() public returns(bool) { x+=8; return false; }
      function add00100() public returns(bool) { x+=4; return false; }
      function f() public {x=0; if (this.add10000() || this.add01000() || this.add00100()) x+=2; else x+=1;} 
  }"
  ["0xA:0xC.f()"]
  [("x==29")]

let%test "test_shortcut_19" = test_exec_tx
  "contract C {  
      uint x;
      function add10000() public returns(bool) { x+=16; return false; }
      function add01000() public returns(bool) { x+=8; return false; }
      function add00100() public returns(bool) { x+=4; return false; }
      function f() public {x=0; if (this.add10000() && this.add01000() && this.add00100()) x+=2; else x+=1;} 
  }"
  ["0xA:0xC.f()"]
  [("x==17")]

let%test "test_shortcut_20" = test_exec_tx
  "contract C {  
      uint x;
      function add10000() public returns(bool) { x+=16; return true; }
      function add01000() public returns(bool) { x+=8; return false; }
      function add00100() public returns(bool) { x+=4; return false; }
      function f() public {x=0; if (this.add10000() && this.add01000() && this.add00100()) x+=2; else x+=1;} 
  }"
  ["0xA:0xC.f()"]
  [("x==25")]

let%test "test_shortcut_21" = test_exec_tx
  "contract C {  
      uint x;
      function add10000() public returns(bool) { x+=16; return true; }
      function add01000() public returns(bool) { x+=8; return true; }
      function add00100() public returns(bool) { x+=4; return false; }
      function f() public {x=0; if (this.add10000() && this.add01000() && this.add00100()) x+=2; else x+=1;} 
  }"
  ["0xA:0xC.f()"]
  [("x==29")]

let%test "test_shortcut_22" = test_exec_tx
  "contract C {  
      uint x;
      function add10000() public returns(bool) { x+=16; return true; }
      function add01000() public returns(bool) { x+=8; return true; }
      function add00100() public returns(bool) { x+=4; return true; }
      function f() public {x=0; if (this.add10000() && this.add01000() && this.add00100()) x+=2; else x+=1;} 
  }"
  ["0xA:0xC.f()"]
  [("x==30")]


(********************************************************************************
 * Variable mutability modifiers
 ********************************************************************************)

let%test "test_var_mutability_1" = test_exec_tx
  "contract C {
      uint constant x = 1;
      function f() public { x = 2; }
  }"
  ["0xA:0xC.f()"] 
  [("x==1");]

let%test "test_var_mutability_2" = test_exec_tx
  "contract C {
      uint immutable x;
      constructor() { x = 2; }
  }"
  ["0xA:0xC.f()"] 
  [("x==2");]

let%test "test_var_mutability_3" = test_exec_tx
  "contract C {
      uint immutable x;
      constructor() { x = 2; }
      function f() public { x = 3; }
  }"
  ["0xA:0xC.f()"] 
  [("x==2");]

let%test "test_var_mutability_4" = test_exec_tx
  "contract C {
      uint x;
      constructor() { x = 2; }
      function f() public { x = 3; }
  }"
  ["0xA:0xC.f()"] 
  [("x==3");]

let%test "test_var_mutability_5" = test_exec_tx
  "contract C {
    int constant N=1;
    int x;
    function f(int n) external { if (n>0) x+=1; else N=0; }
  }"
  ["0xA:0xC.f(1)"; "0xA:0xC.f(1)"] 
  ["x==2"]

let%test "test_var_mutability_5" = test_exec_tx
  "contract C {
    int constant N=1;
    int x;
    function g(int n) public { if (n>0) x+=1; else N=0; }
    function f(int n) public { this.g(n); x+=1; } 
  }"
  ["0xA:0xC.f(1)"; "0xA:0xC.f(0)"] 
  ["x==2"]

(*
let%test "test_var_mutability_constructor_revert" = test_exec_tx
  "contract C {
      uint constant x = 1;
      constructor() { x = 2; }
  }"
  [] 
  [("x==1");]
*)

(********************************************************************************
 * Function mutability modifiers
 ********************************************************************************)

let%test "test_fun_mutability_1" = test_exec_tx
  "contract C {
      uint x;
      function f() public { x = 1; }
  }"
  ["0xA:0xC.f()"] 
  [("x==1");]

let%test "test_fun_mutability_2" = test_exec_tx
  "contract C {
      uint x;
      function f() public view { x = 1; }
  }"
  ["0xA:0xC.f()"] 
  [("x==0");] (* f cannot be declared as view because it (potentially) modifies the state *)

(* the following contract would not pass typechecking, but runtime is ok *)
let%test "test_fun_mutability_3" = test_exec_tx
  "contract C {
      uint x;
      function g() public view { }
      function f() public { this.g(); x = 1; }
  }"
  ["0xA:0xC.f()"] 
  [("x==1");]

let%test "test_fun_mutability_4" = test_exec_tx
  "contract C {
      uint x;
      constructor() { x = 1; }
      function g() public view returns(uint) { uint y; y = x+1; return y; }
      function f() public { x = this.g(); }  
  }"
  ["0xA:0xC.f()"] 
  [("x==2");]

let%test "test_fun_mutability_5" = test_exec_tx
  "contract C {
      uint x;
      constructor() { x = 1; }
      function g() public pure returns(uint) { uint y; y = x+1; return y; }
      function f() public { x = this.g(); }  
  }"
  ["0xA:0xC.f()"] 
  [("x==1");]

let%test "test_fun_mutability_6" = test_exec_tx
  "contract C {
      uint x;
      function g() public view { uint y; y=block.number; }  
      function f() public { this.g(); x=1; }  
  }"
  ["0xA:0xC.f()"] 
  [("x==1");]

let%test "test_fun_mutability_7" = test_exec_tx
  "contract C {
      uint x;
      function g() public pure { uint y; y=block.number; }  
      function f() public { this.g(); x=1; }  
  }"
  ["0xA:0xC.f()"] 
  [("x==0");]

let%test "test_fun_mutability_8" = test_exec_tx
  "contract C {
      uint x;
      mapping (uint => uint) m;
      constructor() { m[1]=2; }
      function g(uint i) public view returns(uint) { return (m[i]); }  
      function f() public { x = this.g(1); }  
  }"
  ["0xA:0xC.f()"] 
  [("x==2");]

let%test "test_fun_mutability_9" = test_exec_tx
  "contract C {
      uint x;
      mapping (uint => uint) m;
      constructor() { m[1]=2; }
      function g(uint i) public pure returns(uint) { return (m[i]); }  
      function f() public { x = this.g(1); }  
  }"
  ["0xA:0xC.f()"] 
  [("x==0");]

let%test "test_fun_mutability_10" = test_exec_tx
  "contract C {
      uint x;
      function g() public view { uint y; y=address(this).balance; }  
      function f() public { this.g(); x=1; }  
  }"
  ["0xA:0xC.f()"] 
  [("x==1");]

let%test "test_fun_mutability_11" = test_exec_tx
  "contract C {
      uint x;
      function g() public pure { uint y; y=address(this).balance; }  
      function f() public { this.g(); x=1; }  
  }"
  ["0xA:0xC.f()"] 
  [("x==0");]

let%test "test_fun_mutability_12" = test_exec_tx
  "contract C {
      uint x;
      function g() public payable { x=5; } 
      function f() public { 
        uint b; 
        b = address(this).balance;
        msg.sender.transfer(1); 
        x = b - address(this).balance;
      }  
  }"
  ["0xA:0xC.g{value : 50}()"; "0xA:0xC.f()"] 
  ["this.balance==49"; "x==1"]

let%test "test_fun_mutability_13" = test_exec_tx
  "contract C {
      uint x;
      function g() public payable { x=5; } 
      function f() public view { 
        uint b; 
        b = address(this).balance;
        msg.sender.transfer(1); 
        x = b - address(this).balance;
      }  
  }"
  ["0xA:0xC.g{value : 50}()"; "0xA:0xC.f()"] 
  ["this.balance==50"; "x==5"]

let%test "test_fun_mutability_14" = test_exec_tx
  "contract C {
      uint x;
      function g() public payable { x=5; } 
      function f() public view { 
        msg.sender.transfer(1); 
      }  
  }"
  ["0xA:0xC.g{value : 50}()"; "0xA:0xC.f()"] 
  ["this.balance==50"; "x==5"]

let%test "test_fun_mutability_15" = test_exec_tx
  "contract C {
      uint x;
      mapping (uint => uint) m;
      function g(uint i) public view returns(uint) { return (m[i]); } 
      function f() public { m[1] = 2; x = this.g(1); }
  }"
  ["0xA:0xC.f()"] 
  ["x==2"]

let%test "test_fun_mutability_16" = test_exec_tx
  "contract C {
      uint x;
      mapping (uint => uint) m;
      constructor() { m[1] = 2; }
      function g(uint i) public pure returns(uint) { return (m[i]); } 
      function f() public { x = this.g(1); }
  }"
  ["0xA:0xC.f()"] 
  ["x==0"]

let%test "test_fun_mutability_17" = test_exec_tx
  "contract C {
      uint x;
      mapping (uint => uint) immutable m;
      function g() public { m[1] = 2; } 
      function f() public { x = m[1]+1; }
  }"
  ["0xA:0xC.g()"; "0xA:0xC.f()"] 
  ["x==1"]

let%test "test_fun_mutability_18" = test_exec_tx
  "contract C {
      uint x;
      mapping (uint => uint) m;
      function g() public { m[1] = 2; } 
      function h() public view returns(uint) { return(m[1]+1); }
      function f() public { x = this.h(); }
  }"
  ["0xA:0xC.g()"; "0xA:0xC.f()"] 
  ["x==3"]

(* initializers of state variables take the declared type *)

let c_init = "contract C {
    uint constant MIN = 2;
    uint immutable cap = 10;
    int constant OFFSET = 3;
    uint x = 5;
    int y = 7;
    uint total;

    function deposit() public payable {
        require(msg.value >= MIN);
        require(total + msg.value <= cap);
        total += msg.value;
    }
    function incX(uint n) public { x = x + n; }
    function shiftY(int n) public { y = y + n - OFFSET; }
}"

let%test "test_init_value_1" = test_exec_tx
  c_init
  ["0xA:0xC.deposit{value: 2}()"; "0xA:0xC.deposit{value: 8}()"]
  ["total==10"]

let%test "test_init_value_2" = test_exec_tx
  c_init
  ["0xA:0xC.deposit{value: 1}()"; "0xA:0xC.deposit{value: 6}()"; "0xA:0xC.deposit{value: 5}()"]
  ["total==6"]

let%test "test_init_value_3" = test_exec_tx
  c_init
  ["0xA:0xC.incX(3)"; "0xA:0xC.shiftY(1)"]
  ["x==8"; "y==5"]

(* division: literal expressions are evaluated with arbitrary precision,
   while division between runtime values truncates towards zero *)

let c_div = "contract C {
    int x;
    uint u;
    bool b;
    function f(int y) public { x = y * ((1 / 3) * 6); }
    function g(int y) public { x = y * 1 / 3 * 6; }
    function sdiv(int a, int c) public { x = a / c; }
    function sdivNeg(int a, int c) public { x = (0 - a) / c; }
    function sdivNeg2(int a, int c) public { x = a / (0 - c); }
    function udiv(uint a, uint c) public { u = a / c; }
    function big() public { u = (4611686018427387902 * 4) / 8; }
    function cmp() public { b = (1 / 3) * 3 == 1; }
}"

let%test "test_div_1" = test_exec_tx
  c_div
  ["0xA:0xC.f(5)"]
  ["x==10"]

let%test "test_div_2" = test_exec_tx
  c_div
  ["0xA:0xC.g(5)"]
  ["x==6"]

let%test "test_div_3" = test_exec_tx
  c_div
  ["0xA:0xC.udiv(7,2)"]
  ["u==3"]

let%test "test_div_4" = test_exec_tx
  c_div
  ["0xA:0xC.sdivNeg(7,2)"]
  ["x==-3"]

let%test "test_div_5" = test_exec_tx
  c_div
  ["0xA:0xC.sdivNeg2(7,2)"; "0xA:0xC.sdiv(10,4)"]
  ["x==2"]

(* division by zero reverts *)
let%test "test_div_6" = test_exec_tx
  c_div
  ["0xA:0xC.udiv(7,2)"; "0xA:0xC.udiv(1,0)"]
  ["u==3"]

let%test "test_div_7" = test_exec_tx
  c_div
  ["0xA:0xC.big()"; "0xA:0xC.cmp()"]
  ["u==2305843009213693951"; "b"]

(* a non-integer literal in a non-literal context makes the deploy fail *)
let%test "test_div_8" =
  let src = "contract C { int x; function f(int y) public { x = y * (2 / 3); } }" in
  let st = init_sysstate |> faucet "0xA" (Z.of_int 100) in
  match exec_tx { txsender="0xA"; txto="0xC"; txfun="constructor"; txargs=[Addr src]; txvalue=Z.of_int 0; } st with
  | Error _ -> true
  | Ok _ -> false

(* transfer to a contract executes its receive() with 2300 gas *)

let d_transfer = "contract D { 
    constructor() payable { } 
    function f(address a) public { payable(a).transfer(1); } 
}"

let%test "test_transfer_receive_1" = test_exec_fun
  "contract C { receive() external payable { require(msg.value == 1); } }"
  d_transfer
  ["0xA:0xD.f(\"0xC\")"]
  [("0xC","this.balance==1"); ("0xD","this.balance==99")]

(* receive() cannot write storage *)
let%test "test_transfer_receive_2" = test_exec_fun
  "contract C { uint x; receive() external payable { x += 1; } }"
  d_transfer
  ["0xA:0xD.f(\"0xC\")"]
  [("0xC","this.balance==0"); ("0xD","this.balance==100"); ("0xC","x==0")]

(* no receive(): the transfer reverts *)
let%test "test_transfer_receive_3" = test_exec_fun
  "contract C { uint x; function g() public { } }"
  d_transfer
  ["0xA:0xD.f(\"0xC\")"]
  [("0xC","this.balance==0"); ("0xD","this.balance==100")]

(* reading storage is allowed (gas units are not counted: in the EVM, two cold
   storage reads would exceed 2300 gas, but the abstract semantics allows
   receive() to succeed, as well as to run out of gas) *)
let%test "test_transfer_receive_4" = test_exec_fun
  "contract C { uint x; receive() external payable { require(x == 0); } }"
  d_transfer
  ["0xA:0xD.f(\"0xC\")"]
  [("0xC","this.balance==1")]

let%test "test_transfer_receive_5" = test_exec_fun
  "contract C { uint x; uint y; receive() external payable { require(x == y); } }"
  d_transfer
  ["0xA:0xD.f(\"0xC\")"]
  [("0xC","this.balance==1")]

(* after receive() returns, the restrictions no longer apply *)
let%test "test_transfer_receive_6" = test_exec_fun
  "contract C { receive() external payable { } }"
  "contract D { 
      uint x; uint y;
      constructor() payable { } 
      function f(address a) public { payable(a).transfer(1); x = 1; y = x + 1; } 
  }"
  ["0xA:0xD.f(\"0xC\")"]
  [("0xC","this.balance==1"); ("0xD","y==2")]

(* the restrictions also apply to the functions called by receive() *)
let%test "test_transfer_receive_7" = test_exec_fun
  "contract C { uint x; receive() external payable { this.g(); } function g() public { x = 1; } }"
  d_transfer
  ["0xA:0xD.f(\"0xC\")"]
  [("0xC","this.balance==0"); ("0xD","this.balance==100"); ("0xC","x==0")]

(* calls without ETH are allowed *)
let%test "test_transfer_receive_8" = test_exec_fun
  "contract C { uint x; receive() external payable { this.g(); } function g() public view { require(x == 0); } }"
  d_transfer
  ["0xA:0xD.f(\"0xC\")"]
  [("0xC","this.balance==1")]

(* sending ETH is not allowed *)
let%test "test_transfer_receive_9" = test_exec_fun
  "contract C { receive() external payable { payable(msg.sender).transfer(1); } }"
  "contract D { 
      constructor() payable { } 
      function f(address a) public { payable(a).transfer(2); } 
      receive() external payable { }
  }"
  ["0xA:0xD.f(\"0xC\")"]
  [("0xC","this.balance==0"); ("0xD","this.balance==100")]

(* fallback and low-level calls *)

(* a transaction calling a function that does not exist executes fallback() *)
let%test "test_fallback_1" = test_exec_tx
  "contract C { uint x; fallback() external { x = x + 1; } function f() public { x = 10; } }"
  ["0xA:0xC.g()"; "0xA:0xC.g()"]
  ["x==2"]

let%test "test_fallback_2" = test_exec_tx
  "contract C { uint x; function f() public { x = 10; } }"
  ["0xA:0xC.g()"; "0xA:0xC.f()"]
  ["x==10"]

let d_lowcall = "contract D {
    bool succ;
    uint y;
    constructor() payable { }
    function call_f(address a, uint n) public { y = 1; (succ, ) = a.call(abi.encodeWithSignature(\"f(uint256)\", n)); }
    function call_empty(address a, uint v) public { (succ, ) = a.call{value: v}(\"\"); }
}"

let%test "test_lowcall_1" = test_exec_fun
  "contract C { uint x; function f(uint n) public { x = n; } }"
  d_lowcall
  ["0xA:0xD.call_f(\"0xC\", 51)"]
  [("0xC","x==51"); ("0xD","succ"); ("0xD","y==1")]

(* the callee fails: its effects are undone, while those of the caller are not *)
let%test "test_lowcall_2" = test_exec_fun
  "contract C { uint x; function f(uint n) public { x = n; require(n < 10); } }"
  d_lowcall
  ["0xA:0xD.call_f(\"0xC\", 51)"]
  [("0xC","x==0"); ("0xD","!succ"); ("0xD","y==1")]

(* nested calls: a failed inner call is rolled back, while the outer one continues *)
let%test "test_lowcall_3" = test_exec_fun
  "contract C { 
      uint x;
      function f(uint n) public { 
        x = 1; 
        (bool b, ) = address(this).call(abi.encodeWithSignature(\"g()\")); 
        if (!b) x = x + 10; 
      } 
      function g() public { x = 5; require(false); }
  }"
  d_lowcall
  ["0xA:0xD.call_f(\"0xC\", 0)"]
  [("0xC","x==11"); ("0xD","succ")]

(* nested calls: a successful inner call is rolled back if the outer one fails *)
let%test "test_lowcall_4" = test_exec_fun
  "contract C { 
      uint x;
      function f(uint n) public { 
        (bool b, ) = address(this).call(abi.encodeWithSignature(\"g()\")); 
        require(!b);
      } 
      function g() public { x = 5; }
  }"
  d_lowcall
  ["0xA:0xD.call_f(\"0xC\", 0)"]
  [("0xC","x==0"); ("0xD","!succ"); ("0xD","y==1")]

(* within a receive() called by transfer, sending ETH with a low-level call
   makes receive() run out of gas (and the transfer revert) *)
let%test "test_lowcall_5" = test_exec_fun
  "contract C { receive() external payable { (bool b, ) = msg.sender.call{value: 1}(\"\"); } }"
  "contract D { 
      constructor() payable { } 
      function f(address a) public { payable(a).transfer(2); } 
      receive() external payable { }
  }"
  ["0xA:0xD.f(\"0xC\")"]
  [("0xC","this.balance==0"); ("0xD","this.balance==100")]

(* within a receive() called by transfer, a low-level call without ETH is allowed,
   but the callee cannot write storage: the call fails, and receive() continues
   (in the EVM, receive() might run out of gas, as allowed by the abstract semantics) *)
let%test "test_lowcall_6" = test_exec_fun
  "contract C { uint x; receive() external payable { (bool b, ) = address(this).call(abi.encodeWithSignature(\"g()\")); require(!b); } function g() public { x = 1; } }"
  "contract D { 
      constructor() payable { } 
      function f(address a) public { payable(a).transfer(2); } 
  }"
  ["0xA:0xD.f(\"0xC\")"]
  [("0xC","this.balance==2"); ("0xC","x==0")]

(********************************************************************************
 modifiers
 ********************************************************************************)

let c_mod = "contract C {
    uint x;
    uint t;
    address owner;
    constructor() { owner = msg.sender; }
    modifier onlyOwner { require(msg.sender == owner); _; }
    modifier log(uint d) { t = t * 10 + d; _; t = t * 10 + d; }
    modifier inc() { x = x + 1; _; }
    modifier check(uint v) { require(v == x); _; }
    function f() public onlyOwner { x = 7; }
    function g() public log(1) log(2) { t = t * 10 + 3; }
    function h() public inc check(x) { x = x + 10; }
    function k() public log(1) check(5) { }
}"

let%test "test_modifier_1" = test_exec_tx c_mod ["0xB:0xC.f()"] ["x==0"]
let%test "test_modifier_2" = test_exec_tx c_mod ["0xA:0xC.f()"] ["x==7"]
let%test "test_modifier_3" = test_exec_tx c_mod ["0xA:0xC.g()"] ["t==12321"]
(* the arguments of check are evaluated after inc has incremented x *)
let%test "test_modifier_4" = test_exec_tx c_mod ["0xA:0xC.h()"] ["x==11"]
(* check fails: the effects of log are reverted *)
let%test "test_modifier_5" = test_exec_tx c_mod ["0xA:0xC.k()"] ["t==0"]
let%test "test_modifier_6" = test_exec_tx c_mod ["0xA:0xC.f()"; "0xA:0xC.k()"] ["t==0"]

(* a function that terminates without return returns the default values *)
let%test "test_default_return_1" = test_exec_fun
  "contract C { 
      function f(bool b) public pure returns (uint) { if (b) return 5; }
      function g() public pure returns (bool, int) { }
  }"
  "contract D {
      uint y; uint z;
      constructor() payable { }
      function run(address a) public { y = C(a).f(true); z = C(a).f(false); }
  }"
  ["0xA:0xD.run(\"0xC\")"]
  [("0xD","y==5"); ("0xD","z==0")]

(********************************************************************************
 multiple return values
 ********************************************************************************)

let c_decons = "contract C {
    int x;
    bool b;
    uint u;
    function set(int x_, bool b_) public { x = x_; b = b_; }
    function f() public view returns (int,bool) { return(x,b); }
    function g() public { int y; bool z; (y,z) = this.f(); x +=y; b = !z; }
    function h(uint n) public pure returns (uint,bool,uint) { return (n+1, n > 5, n*2); }
    function k() public { (u, , ) = this.h(2); (, b, ) = this.h(10); }
    function fwd() public view returns (int,bool) { return this.f(); }
    function l() public { (int y, bool z) = this.fwd(); x = y + 1; b = z; }
    function noret() public pure returns (int,bool) { }
    function m() public { x = 5; b = true; (x, b) = this.noret(); }
  }"

let%test "test_decons_1" = test_exec_tx c_decons ["0xA:0xC.set(3, false)"; "0xA:0xC.g()"] ["x==6"; "b"]
let%test "test_decons_2" = test_exec_tx c_decons ["0xA:0xC.k()"] ["u==3"; "b"]
let%test "test_decons_3" = test_exec_tx c_decons ["0xA:0xC.set(4, true)"; "0xA:0xC.l()"] ["x==5"; "b"]
let%test "test_decons_4" = test_exec_tx c_decons ["0xA:0xC.m()"] ["x==0"; "!b"]

(********************************************************************************
 checked arithmetic (uint256, int256), conversions, default values of local variables
 ********************************************************************************)

let uint_max = "115792089237316195423570985008687907853269984665640564039457584007913129639935"
let int_max = "57896044618658097711785492504343953926634992332820282019728792003956564819967"
let int_min = "-57896044618658097711785492504343953926634992332820282019728792003956564819968"

let c_arith = "contract C {
    uint x;
    int y;
    bool b;
    function setMax() public { x = " ^ uint_max ^ "; }
    function add(uint n) public { x = x + n; }
    function mul(uint n) public { x = x * n; }
    function setMin() public { y = " ^ int_min ^ "; }
    function setMaxInt() public { y = " ^ int_max ^ "; }
    function addInt(int n) public { y = y + n; }
    function subInt(int n) public { y = y - n; }
    function divInt(int n) public { y = y / n; }
    function divNeg(int n) public { y = y / (-n); }
    function neg(int n) public { y = -n; }
    function negY() public { y = -y; }
    function toUintNeg(int n) public { x = uint(-n); }
    function under(uint n) public { x = n - 1; }
    function toUint(int n) public { x = uint(n); }
    function toInt(uint n) public { y = int(n); }
    function locals() public { address a; int i; b = (a == address(0)) && (i == 0); }
  }"

(* the bounds of uint256 and int256 are representable *)
let%test "test_arith_uint_max" = test_exec_tx c_arith ["0xA:0xC.setMax()"] ["x==" ^ uint_max]
let%test "test_arith_int_min" = test_exec_tx c_arith ["0xA:0xC.setMin()"] ["y==" ^ int_min]
(* overflows revert *)
let%test "test_arith_overflow_add" = test_exec_tx c_arith ["0xA:0xC.setMax()"; "0xA:0xC.add(1)"] ["x==" ^ uint_max]
let%test "test_arith_overflow_mul" = test_exec_tx c_arith ["0xA:0xC.setMax()"; "0xA:0xC.mul(2)"] ["x==" ^ uint_max]
let%test "test_arith_overflow_int" = test_exec_tx c_arith ["0xA:0xC.setMaxInt()"; "0xA:0xC.addInt(1)"] ["y==" ^ int_max]
let%test "test_arith_underflow_int" = test_exec_tx c_arith ["0xA:0xC.setMin()"; "0xA:0xC.subInt(1)"] ["y==" ^ int_min]
(* int_min / -1 and -int_min do not fit in int256 *)
let%test "test_arith_div_overflow" = test_exec_tx c_arith ["0xA:0xC.setMin()"; "0xA:0xC.divNeg(1)"] ["y==" ^ int_min]
let%test "test_arith_neg_overflow" = test_exec_tx c_arith ["0xA:0xC.setMin()"; "0xA:0xC.negY()"] ["y==" ^ int_min]
let%test "test_arith_neg" = test_exec_tx c_arith ["0xA:0xC.neg(5)"] ["y==-5"]
(* division rounds towards zero *)
let%test "test_arith_div" = test_exec_tx c_arith ["0xA:0xC.subInt(7)"; "0xA:0xC.divInt(2)"] ["y==-3"]
(* uint underflow reverts *)
let%test "test_arith_underflow" = test_exec_tx c_arith ["0xA:0xC.setMax()"; "0xA:0xC.under(0)"] ["x==" ^ uint_max]
(* conversions between int and uint reinterpret the two's complement representation *)
let%test "test_arith_uint_of_int" = test_exec_tx c_arith ["0xA:0xC.toUint(3)"] ["x==3"]
let%test "test_arith_uint_of_neg" = test_exec_tx c_arith ["0xA:0xC.toUintNeg(1)"] ["x==" ^ uint_max]
let%test "test_arith_int_of_uint" = test_exec_tx c_arith ["0xA:0xC.toInt(" ^ uint_max ^ ")"] ["y==-1"]
let%test "test_arith_int_of_big_uint" = test_exec_tx c_arith ["0xA:0xC.toInt(" ^ int_max ^ ")"] ["y==" ^ int_max]
let%test "test_local_defaults" = test_exec_tx c_arith ["0xA:0xC.locals()"] ["b"]

(********************************************************************************
 termination: transactions that terminate with a return keep their effects;
 the semantics has no step bound, tools can bound executions (Step_limit)
 ********************************************************************************)

let c_ret = "contract C {
    uint x;
    function f() public returns (uint) { x = 1; return x; }
    function g(bool b) public returns (uint) { if (b) { uint y; y = 2; x = y; return y; } x = 3; }
    function h() public returns (uint) { x = 4; uint z; z = this.f(); x = x + z + 1; return x; }
    function rec() public { x = x + 1; this.rec(); }
  }"

(* a transaction calling a function that executes return keeps its effects *)
let%test "test_tx_return_1" = test_exec_tx c_ret ["0xA:0xC.f()"] ["x==1"]
(* return within a nested block *)
let%test "test_tx_return_2" = test_exec_tx c_ret ["0xA:0xC.g(true)"] ["x==2"]
(* no return: the function terminates normally *)
let%test "test_tx_return_3" = test_exec_tx c_ret ["0xA:0xC.g(false)"] ["x==3"]
(* return after a nested call that also returns *)
let%test "test_tx_return_4" = test_exec_tx c_ret ["0xA:0xC.h()"] ["x==3"]

(* a low-level call to a function that executes return keeps its effects *)
let%test "test_lowcall_return" = test_exec_fun
  "contract C { uint x; function f() public returns (uint) { x = 7; return 1; } }"
  "contract D { bool b; constructor() payable { } function g(address a) public { (b, ) = a.call(abi.encodeWithSignature(\"f()\")); } }"
  ["0xA:0xD.g(\"0xC\")"]
  [("0xC", "x==7"); ("0xD", "b")]

let st_ret () =
  init_sysstate
  |> faucet "0xA" (Z.of_int 100)
  |> deploy_contract { txsender="0xA"; txto="0xC"; txfun="constructor"; txargs=[]; txvalue=Z.of_int 0; } c_ret

(* a bounded execution of a terminating transaction has the same outcome as the semantics *)
let%test "test_bounded_terminating" =
  let tx = parse_transaction "0xA:0xC.h()" in
  let st = st_ret () in
  match exec_tx tx st, exec_tx_with (exec_cmd_bounded 10_000) tx st with
  | Ok st1, Ok st2 -> (st1.accounts "0xC").storage "x" = Uint (Z.of_int 3) && (st2.accounts "0xC").storage "x" = Uint (Z.of_int 3)
  | _ -> false

(* infinite recursion: a bounded execution raises Step_limit, which is not a revert *)
let%test "test_bounded_step_limit" =
  match exec_tx_with (exec_cmd_bounded 10_000) (parse_transaction "0xA:0xC.rec()") (st_ret ()) with
  | exception Step_limit -> true
  | _ -> false

(******************************************************************************)
(*         Deployment at an address that already holds ETH (no code)           *)
(******************************************************************************)

let c_prefunded = "contract C {
    uint b;
    constructor() payable { b = address(this).balance; }
  }"

(* the contract keeps the balance of the account, which the constructor observes *)
let%test "test_deploy_prefunded" =
  let st = init_sysstate
    |> faucet "0xA" (Z.of_int 100)
    |> faucet "0xC" (Z.of_int 50)
    |> deploy_contract { txsender="0xA"; txto="0xC"; txfun="constructor"; txargs=[]; txvalue=Z.of_int 10; } c_prefunded in
  (st.accounts "0xC").code <> None
  && (st.accounts "0xC").balance = Z.of_int 60
  && (st.accounts "0xC").storage "b" = Uint (Z.of_int 60)
  && (st.accounts "0xA").balance = Z.of_int 90

(* an address that already holds a contract cannot be deployed again *)
let%test "test_deploy_twice" =
  let tx = { txsender="0xA"; txto="0xC"; txfun="constructor"; txargs=[]; txvalue=Z.of_int 0; } in
  let st = init_sysstate |> faucet "0xA" (Z.of_int 100) |> deploy_contract tx c_prefunded in
  match deploy_contract tx c_prefunded st with
  | exception Failure _ -> true
  | _ -> false
