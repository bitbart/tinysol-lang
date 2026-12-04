open TinysolLib.Utils
open TinysolLib.Typechecker

let test_typecheck (src: string) (exp : bool)=
  let c = src |> parse_contract |> preprocess_contract in 
  match typecheck_contract c with
    | Ok() -> exp
    | _ -> not exp  

let%test "test_typecheck_0" = test_typecheck 
  "contract C0 { }"
  true

let%test "test_typecheck_1" = test_typecheck 
"contract C {
    int x;
    bool b;
  
    function g() public { 
        if (b) x = x+1;
        else b=true;
    }
}" 
true

let%test "test_typecheck_2" = test_typecheck
"contract C {
    int x;
    address owner;
  
    constructor() { owner = msg.sender; }

    function f() public { 
        require(msg.sender == owner);
        x = x+1;
    }
}"
true

let%test "test_typecheck_3" = test_typecheck
"contract C {
    int x;
  
    function f() public payable { 
        require(msg.value > 0);
        x = x+1;
    }
}"
true

let%test "test_typecheck_4" = test_typecheck 
"contract C {
    int x;
  
    function f() public payable { 
        x = x+1;
        require(x > 0 && msg.value > 0);
    }
}"
true

let%test "test_typecheck_base_1" = test_typecheck 
"contract C {
    int x;
    function f(bool b) public { x = b; }
}"
false

let%test "test_typecheck_base_2" = test_typecheck 
"contract C {
    int x;
    function f(bool x) public { x = true; }
}"
true

let%test "test_typecheck_base_3" = test_typecheck 
"contract C {
    int x;
    function f(bool x) public { x = 1; }
}"
false

let%test "test_typecheck_base_4" = test_typecheck 
"contract C {
    int x;
    function f() public { x = x+1; }
}"
true

let%test "test_typecheck_base_5" = test_typecheck 
"contract C {
    int x;
    function f() public { x = x-1; }
}"
true

let%test "test_typecheck_base_6" = test_typecheck 
"contract C {
    uint x;
    function f() public { x = x-1; }
}"
true

let%test "test_typecheck_base_7" = test_typecheck 
"contract C {
    address x;
    function f() public { x = x-1; }
}"
false

let%test "test_typecheck_base_8" = test_typecheck 
"contract C {
    int x;
    function f() public { x = -1; }
}"
true

let%test "test_typecheck_base_9" = test_typecheck 
"contract C {
    uint x;
    function f() public { x = -1; }
}"
false

let%test "test_typecheck_base_10" = test_typecheck 
"contract C {
    uint x;
    function f() public { x = 2-1; }
}"
true

let%test "test_typecheck_base_11" = test_typecheck 
"contract C {
    uint x;
    function f() public { x = 2+1; }
}"
true

let%test "test_typecheck_base_12" = test_typecheck 
"contract C {
    uint x;
    function f(int x) public { x = -1; }
}"
true

let%test "test_typecheck_base_14" = test_typecheck 
"contract C {
    int x;
    function f(uint x) public { x = -1; }
}"
false

let%test "test_typecheck_base_15" = test_typecheck 
"contract C {
    int x; bool b;
    function f(uint x) public { x = b; }
}"
false

let%test "test_typecheck_base_16" = test_typecheck 
"contract C {
    int x; bool b;
    function f(uint x) public { b = x; }
}"
false

let%test "test_typecheck_base_17" = test_typecheck 
"contract C {
    int x; address a;
    function f(uint x) public { x = a; }
}"
false

let%test "test_typecheck_base_18" = test_typecheck 
"contract C {
    int x; address a;
    function f(uint x) public { a = x; }
}"
false

let%test "test_typecheck_base_19" = test_typecheck 
"contract C {
    int x;
    function f(uint y) public { y = x; }
}"
false

let%test "test_typecheck_base_20" = test_typecheck 
"contract C {
    int x;
    // uint is not convertible to int
    function f(uint y) public { x = y; }
}"
false

let%test "test_typecheck_base_21" = test_typecheck 
"contract C {
    int x;
    // uint is not comparable to int
    function f(uint y) public { require (x < y); }
}"
false

let%test "test_typecheck_base_22" = test_typecheck 
"contract C {
    uint x;
    // uint is not comparable to int
    function f(int y) public { require (x < y); }
}"
false

let%test "test_typecheck_base_23" = test_typecheck 
"contract C {
    int x;
    function f(int y) public { require (x < y && y < -5); }
}"
true

let%test "test_typecheck_base_24" = test_typecheck 
"contract C {
    uint x;
    function f(uint y) public { require (x < y && y < 5); }
}"
true

let%test "test_typecheck_base_26" = test_typecheck 
"contract C {
    uint x;
    function f(uint y) public { require (x < y && y == x+5); }
}"
true

let%test "test_typecheck_base_27" = test_typecheck 
"contract C {
    int x;
    function f(int y) public { require (x < y && y != 5); }
}"
true

let%test "test_typecheck_base_28" = test_typecheck 
"contract C {
    uint x;
    function f(int y) public { if (true || false) x=1; else x=-1; }
}"
true (* this is not be type-checkable by solc *)

let%test "test_typecheck_base_29" = test_typecheck 
"contract C {
    uint x;
    function f(int y) public { x = 1+3; if (x>3) x=1; else x=-1; }
}"
false

let%test "test_typecheck_base_30" = test_typecheck 
"contract C {
    uint x;
    function f(int y) public { if (2<3 || false) x=1; else x=-1; }
}"
true (* this is not be type-checkable by solc *)

let%test "test_typecheck_cast_1" = test_typecheck 
"contract C {
    int x;
    function f(uint y) public { require uint(x) < y; x = int(y); }
}"
true

let%test "test_typecheck_cast_2" = test_typecheck 
"contract C {
    int x;
    function f(uint y) public { require int(y) < x; y = uint(x); }
}"
true

let%test "test_typecheck_cast_3" = test_typecheck 
"contract C {
    int x;
    function f(uint y) public { require int(y)+x < 7; y = uint(x) + 1; }
}"
true

let%test "test_typecheck_cast_4" = test_typecheck 
  "contract C {
      uint x;
      function f(int y) public { x=7; x = uint(y)-1; }
  }"
  true

let%test "test_typecheck_block_1" = test_typecheck 
"contract C {
    uint x;
    function f(int x) public { x = -1; { bool x; x = true; } x = x+1; }
}"
true

let%test "test_typecheck_block_2" = test_typecheck 
"contract C {
    int x;
    function f() public { { int y; y=x+1; } }
}"
true

let%test "test_typecheck_decl_1" = test_typecheck 
"contract C {
    int x;
    int x;
    function f(int y) public { require x+y < 7; }
}"
false

let%test "test_typecheck_decl_2" = test_typecheck 
"contract C {
    int x;
    function f(int y) public { require x+y < 7; }
    function g(bool b) public { require b; }
    function h(address a) public { }
    function f(bool b) public { require b; }
}"
false

let%test "test_typecheck_decl_3" = test_typecheck 
"contract C {
    int x;
    function f(int y) public { require x+y < 7; }
    function g(bool b) public { require b; }
    function h(address a) public { }
}"
true

let%test "test_typecheck_decl_4" = test_typecheck 
"contract C {
    int x;
    constructor(int y) { x=y; }
    function g(bool b) public { require b; }
    constructor() { x=1; }
}"
false

let%test "test_typecheck_decl_5" = test_typecheck 
"contract C {
    int x;
    function f(int b, address a, bool b) public { require b; }
}"
false

let%test "test_typecheck_decl_6" = test_typecheck 
"contract C {
    int x;
    function f(int x) public { }
}"
true

let%test "test_typecheck_decl_7" = test_typecheck 
"contract C {
    int x;
    function f(int x) public { int x; x = 1; }
}"
true

let%test "test_typecheck_mapping_1" = test_typecheck 
  "contract C {
      mapping (uint => uint) m;
      uint x;
      function w(uint k, uint v) public { m[k] = v; }
      function r(uint k) public { x = m[k]; }
  }"
  true

let%test "test_typecheck_mapping_2" = test_typecheck 
  "contract C {
      mapping (uint => uint) m;
      uint x;
      function w(uint k, uint v) public { x[k] = v; }
      function r(uint k) public { x = m[k]; }
  }"
  false

let%test "test_typecheck_mapping_3" = test_typecheck 
  "contract C {
      mapping (uint => uint) m;
      uint x;
      function w(uint k, uint v) public { m[k] = v; }
      function r(uint k) public { x[k] = m[k]; }
  }"
  false

let%test "test_typecheck_mapping_4" = test_typecheck 
  "// mappings cannot be local variables
  contract C {
      function f() public { mapping (uint => uint) m; m[0] = 1; }
  }
  "
  false

let%test "test_typecheck_mapping_5" = try 
  "// mappings cannot be local variables
  contract C {
      function f(mapping (uint => uint) m) public { m[0] = 1; }
  }
  "
  |> parse_contract |> typecheck_contract |> fun _ ->  false
  with _ -> true

let%test "test_typecheck_mapping_6" = test_typecheck 
  "contract C {
      mapping (uint => uint) m;
      function f() public { m = 1; }
  }"
  false

let%test "test_typecheck_mapping_7" = test_typecheck 
  "contract C {
      mapping (uint => uint) m;
      function f() public { m[0] = m; }
  }"
  false

let%test "test_typecheck_mapping_8" = test_typecheck 
  "contract C {
      mapping (uint => uint) m;
      function f(int k) public { m[k] = 1; }
  }"
  false

let%test "test_typecheck_mapping_9" = test_typecheck 
  "contract C {
      mapping (uint => uint) m;
      function f(int k) public { m[uint(k)] = 1; }
  }"
  true

let%test "test_typecheck_mapping_10" = test_typecheck 
  "contract C {
      mapping (uint => uint) m;
      int x;
      function f(uint k) public { x = m[k]; }
  }"
  false

let%test "test_typecheck_mapping_11" = test_typecheck 
  "contract C {
      mapping (uint => uint) m;
      int x;
      function f(uint k) public { x = int(m[k]); }
  }"
  true

let%test "test_typecheck_mapping_12" = test_typecheck 
  "contract C {
      mapping (int => int) m;
      int x;
      function f() public { if (m[int(1)]==0) x=2; }
  }"
  true

let%test "test_typecheck_immutable_1" = test_typecheck 
  "contract C {
      int immutable y;
      function f(int k) public { y = k; }
  }"
  false

let%test "test_typecheck_immutable_2" = test_typecheck 
  "contract C {
      int immutable y;
      function f(int k) public { if (k>0) y = k; else k = y; }
  }"
  false

let%test "test_typecheck_immutable_3" = test_typecheck 
  "contract C {
      uint immutable y;
      constructor() { y = 7; }
  }"
  true

let%test "test_typecheck_payable_1" = test_typecheck 
  "contract C { address payable a; function f() public payable { a.transfer(address(this).balance); } }"
  true

let%test "test_typecheck_payable_2" = test_typecheck 
  "contract C { function f(address payable a) public payable { a.transfer(address(this).balance); } }"
  true

let%test "test_typecheck_payable_3" = test_typecheck 
  "contract C { address a; function f() public payable { a.transfer(address(this).balance); } }"
  false

let%test "test_typecheck_payable_4" = test_typecheck 
  "contract C { function f(address a) public payable { a.transfer(address(this).balance); } }"
  false

let%test "test_typecheck_payable_5" = test_typecheck 
  "contract C { uint x; address payable a; function f() public payable { a.transfer(x); } }"
  true

let%test "test_typecheck_payable_6" = test_typecheck 
  "contract C { int x; address payable a; function f() public payable { a.transfer(x); } }"
  false

let%test "test_typecheck_addresscast_1" = test_typecheck 
  "contract C {
      uint immutable y;
      function f() public { address(\"0\").transfer(y); }
  }"
  false

let%test "test_typecheck_ife_1" = test_typecheck 
  "contract C {
      uint x;
      function f(int y,uint z) public { x = (y>5)?y:z; }
  }"
  false

let%test "test_typecheck_ife_2" = test_typecheck 
  "contract C {
      uint x;
      function f(int y,uint z) public { x = ((y>5)?uint(y):z) + 3; }
  }"
  true

let%test "test_typecheck_ife_3" = test_typecheck 
  "// both branches of a conditional expression must have the same type
  contract C {
      int x;
      function f(int y,uint z) public { x = (y>5)?y:z; }
  }"
  false

let%test "test_typecheck_ife_4" = test_typecheck 
  "contract C {
      int x;
      function f(int y,uint z) public { x = ((y>5)?y:int(z)) + 3; }
  }"
  true

let%test "test_typecheck_ife_5" = test_typecheck 
  "contract C {
      uint x;
      function f(uint y) public { x = ((y>5)?y:1) + 3; }
  }"
  true

let%test "test_typecheck_ife_6" = test_typecheck 
  "contract C {
      uint x;
      function f(uint y, int z) public { x = ((y>5)?y:1) + z; }
  }"
  false

let%test "test_typecheck_ife_7" = test_typecheck 
  "contract C {
      uint x;
      function f(uint y) public { x = 1 - ((y>5)?4:5); }
  }"
  false (* this typechecking error is not detected by solc *)

let%test "test_typecheck_ife_8" = test_typecheck 
  "contract C {
      uint x;
      function f(uint y) public { x = -4 + ((y>5)?4:5); }
  }"
  true (* this typechecking error is not detected by solc *)

let%test "test_typecheck_enum_1" = test_typecheck
  "contract C { enum State {IDLE,REQ} State s; function f() public { s = State.REQ; } }"
  true

let%test "test_typecheck_enum_2" = test_typecheck
  "contract C { enum State {IDLE,REQ} State s; function f() public { s = State.req; } }"
  false

let%test "test_typecheck_enum_3" = test_typecheck
  "contract C { enum State {IDLE,REQ} State s; function f() public { s = Stat.REQ; } }"
  false

let%test "test_typecheck_enum_4" = test_typecheck
  "contract C { enum State {IDLE,REQ,IDLE} State s; function f() public { s = State.REQ; } }"
  false

let%test "test_typecheck_enum_5" = test_typecheck
  "contract C { enum E1 {A1,B1} enum E2 {A2,B2} enum E3 {A1,B1} E1 s; function f() public { s = E1.A1; } }"
  true

let%test "test_typecheck_enum_6" = test_typecheck
  "contract C { enum E1 {A1,B1} enum E2 {A2,B2} enum E1 {A1,B1} E1 s; function f() public { s = E1.A1; } }"
  false


(********************************************************************************
 * Function mutability modifiers
 ********************************************************************************)

let%test "test_typecheck_mutability_1" = test_typecheck
  "contract C {
      uint x;
      function f() public { x = 1; }
  }"
  true

let%test "test_typecheck_mutability_2" = test_typecheck
  "contract C {
      uint x;
      function f() public view { x = 1; }
  }"
  false (* f cannot be declared as view because it (potentially) modifies the state *)

let%test "test_typecheck_mutability_3" = test_typecheck
  "contract C {
      uint x;
      function f(uint y) public pure { uint z; z = x*y; }
  }"
  false (* f cannot be declared as pure because it (potentially) depends on the state *)

let%test "test_typecheck_mutability_4" = test_typecheck
  "contract C {
      uint x;
      function f(uint y) public pure { uint z; z = y*y; }
  }"
  true (* f is pure because it does not depend on the state *)

let%test "test_typecheck_mutability_5" = test_typecheck
  "contract C {
    uint x;
    constructor() { x = 1; }
    function f() public { require(msg.value == 0); x = 2; }
  }"
  false (* msg.value can only be used in payable functions *)

let%test "test_typecheck_mutability_6" = test_typecheck
  "contract C {
    uint x;
    constructor() { x = 1; }
    function f() public payable { require(msg.value == 0); x = 2; }
  }"
  true

let%test "test_typecheck_mutability_7" = test_typecheck
  "contract C {
    uint x;
    constructor() pure { skip; }
  }"
  false

let%test "test_typecheck_mutability_8" = test_typecheck
  "contract C {
    uint x;
    constructor() view { skip; }
  }"
  false

let%test "test_typecheck_mutability_9" = test_typecheck
  "contract C {
    uint x;
    constructor() { x = msg.value; }
  }"
  false

let%test "test_typecheck_mutability_view_read_ok" = test_typecheck
  "contract Reader { 
     uint stateVar; 
     function read() public view { 
       uint temp; 
       temp = stateVar;
     } 
   }"
  true

let%test "test_typecheck_mutability_view_write_fail" = test_typecheck
  "contract Writer { 
     uint stateVar; 
     function write() public view { 
        stateVar = 20; 
     } 
   }"
  false

let%test "test_typecheck_mutability_pure_read_state_fail" = test_typecheck
  "contract PureFail { 
     uint stateVar; 
     function calc() public pure { 
       uint temp; 
       temp = stateVar; 
     } 
   }"
  false

let%test "test_typecheck_mutability_pure_local_ok" = test_typecheck
  "contract PureCalc { 
     function add(uint a, uint b) public pure { 
       uint res; 
       res = a + b; 
     } 
   }"
  true

let%test "test_typecheck_mutability_pure_shadowing_ok" = test_typecheck
  "contract Shadow { 
     uint x; 
     function f() public pure { 
       uint x; 
       x = 10; 
     } 
   }"
  true

let%test "test_typecheck_mutability_payable_ok" = test_typecheck
  "contract Bank { 
     uint bal; 
     function deposit() public payable { 
       uint amount;
       amount = msg.value;
       bal = bal + amount; 
     } 
   }"
  true

let%test "test_typecheck_mutability_nonpayable_fail" = test_typecheck
  "contract Greedy { 
     function payMe() public { 
       uint val; 
       val = msg.value; 
     } 
   }"
  false

let%test "test_typecheck_mutability_view_calls_nonpayable_fail" = test_typecheck
  "contract Caller { 
     function bad() public { } 
     function f() public view { 
       this.bad();
     } 
   }"
  false

let%test "test_typecheck_mutability_pure_calls_view_fail" = test_typecheck
  "contract Caller { 
     function bad() public view { } 
     function f() public pure { 
       this.bad();
     } 
   }"
  false

let%test "test_typecheck_mutability_view_calls_pure_ok" = test_typecheck
  "contract Caller { 
     function good() public pure { } 
     function f() public view { 
       this.good();
     } 
   }"
  true

let%test "test_typecheck_mutability_nonpayable_calls_view_ok" = test_typecheck
  "contract Caller { 
     uint x;
     function good() public view { uint y; y=x; } 
     function f() public { 
       this.good();
     } 
   }"
  true

let%test "test_typecheck_mutability_payable_calls_payable_ok" = test_typecheck
  "contract Caller { 
     uint x;
     function good() public { uint y; y=x; } 
     function f() public payable { 
       x = msg.value; this.good();
     } 
   }"
  true

let%test "test_typecheck_mutability_nonpayable_send" = test_typecheck
  "contract C { 
    function f(address a) public {
        if (address(this).balance > 0)
            payable(a).transfer(1);
    }
  }"
  true


(********************************************************************************
 * Variable mutability modifiers
 ********************************************************************************)

let%test "test_typecheck_var_mutability_1" = test_typecheck
  "contract C {
    int constant N=1;
    constructor() { } 
    function f(int n) external { }
  }"
  true

let%test "test_typecheck_var_mutability_2" = test_typecheck
  "contract C {
    int constant N=1;
    constructor() { } 
    function f(int n) external { N=2; }
  }"
  false

let%test "test_typecheck_var_mutability_3" = test_typecheck
  "contract C {
    int constant N=1;
    constructor() { N=2; } 
    function f(int n) external { }
  }"
  false

let%test "test_typecheck_var_mutability_4" = test_typecheck
  "contract C {
    int constant N;
    constructor() { } 
    function f(int n) external { }
  }"
  false

let%test "test_typecheck_var_mutability_5" = test_typecheck
  "contract C {
    int constant N=1;
    constructor() { N+=2; }
  }"
  false

let%test "test_typecheck_var_mutability_6" = test_typecheck
  "contract C {
    bool constant B=true;
    constructor() { (B, ) = msg.sender.call(\"\"); }
  }"
  false

let%test "test_typecheck_var_mutability_7" = test_typecheck
  "contract C {
    int constant N=1;
    function f() external { if (N==1) { N=2; } }
  }"
  false

(* locals and parameters shadow constants *)
let%test "test_typecheck_var_mutability_8" = test_typecheck
  "contract C {
    int constant N=1;
    function f(int N) external { N=2; }
    function g() external { int N; N=3; }
  }"
  true

(* immutables: assigned only in the constructor, even if initialized, and possibly more than once *)
let%test "test_typecheck_var_mutability_9" = test_typecheck
  "contract C {
    int immutable N=1;
    int immutable M;
    constructor() { N=2; M=3; M=4; }
  }"
  true

let%test "test_typecheck_var_mutability_10" = test_typecheck
  "contract C {
    int immutable N;
    function f() external { N=2; }
  }"
  false

let%test "test_typecheck_var_mutability_11" = test_typecheck
  "contract C {
    bool immutable B;
    constructor() { (B, ) = msg.sender.call(\"\"); }
    function f() external { (B, ) = msg.sender.call(\"\"); }
  }"
  false

(* uninitialized immutables are allowed (solc >= 0.8.21) *)
let%test "test_typecheck_var_mutability_12" = test_typecheck
  "contract C {
    int immutable N;
    function f() external view returns(int) { return N; }
  }"
  true

let%test "test_typecheck_var_mutability_13" = test_typecheck
  "contract C {
    mapping (int => int) constant m;
  }"
  false

let%test "test_typecheck_var_mutability_14" = test_typecheck
  "contract C {
    mapping (int => int) immutable m;
  }"
  false
(* division and arbitrary-precision literals *)

let%test "test_typecheck_div_1" = test_typecheck
  "contract C {
      int x;
      function f(int y) public returns(int) { x = y * ((1 / 3) * 6); return x; }
  }"
  true

let%test "test_typecheck_div_2" = test_typecheck
  "contract C {
      int x;
      function f(int y) public returns(int) { x = y * (2 / 3); return x; }
  }"
  false

let%test "test_typecheck_div_3" = test_typecheck
  "contract C {
      uint x;
      function f(uint y) public { x = y / 2 + 7 / 2 * 2; }
  }"
  true

let%test "test_typecheck_div_4" = test_typecheck
  "contract C {
      int x;
      function f() public { x = 7 / 2; }
  }"
  false

let%test "test_typecheck_div_5" = test_typecheck
  "contract C {
      uint x;
      function f(uint y) public { x = y / 0; }
  }"
  true (* as in solc: division by zero is a static error only between literals (here it reverts at runtime) *)

let%test "test_typecheck_div_6" = test_typecheck
  "contract C {
      uint x;
      function f() public { x = 1 / (2 - 2); }
  }"
  false

(* uint and int cannot be mixed *)
let%test "test_typecheck_div_7" = test_typecheck
  "contract C {
      uint x;
      function f(uint a, int b) public { x = a / b; }
  }"
  false

let%test "test_typecheck_div_8" = test_typecheck
  "contract C {
      function f() public pure returns(uint) { return (4611686018427387902 * 4) / 8; }
  }"
  true

(* non-integer literals can only be compared with literals with the same value *)
let%test "test_typecheck_div_9" = test_typecheck
  "contract C {
      bool b;
      function f() public { b = 1 / 2 == 2 / 4; }
  }"
  true

let%test "test_typecheck_div_10" = test_typecheck
  "contract C {
      bool b;
      function f() public { b = 1 / 3 < 1 / 2; }
  }"
  false

let%test "test_typecheck_div_11" = test_typecheck
  "contract C {
      bool b;
      function f() public { b = 1 / 2 == 0; }
  }"
  false

(* return *)
let%test "test_typecheck_return_1" = test_typecheck
  "contract C {
      function f() public pure returns(int) { return 2 / 3; }
  }"
  false

let%test "test_typecheck_return_2" = test_typecheck
  "contract C {
      function f(uint y) public pure returns(uint) { return y; }
  }"
  true

let%test "test_typecheck_return_3" = test_typecheck
  "contract C {
      function f(int y) public pure returns(uint) { return y; }
  }"
  false

let%test "test_typecheck_return_4" = test_typecheck
  "contract C {
      function f(uint y) public pure returns(uint) { return (y, y); }
  }"
  false

(* receive() must be external and payable, with no parameters and no return values *)

let%test "test_typecheck_receive_1" = test_typecheck
  "contract C {
      receive() external payable { }
  }"
  true

let%test "test_typecheck_receive_2" = test_typecheck
  "contract C {
      receive() public payable { }
  }"
  false

let%test "test_typecheck_receive_3" = test_typecheck
  "contract C {
      receive() external { }
  }"
  false

let%test "test_typecheck_receive_4" = test_typecheck
  "contract C {
      receive(int x) external payable { }
  }"
  false

let%test "test_typecheck_receive_5" = test_typecheck
  "contract C {
      receive() external payable returns (int) { return 1; }
  }"
  false

let%test "test_typecheck_receive_6" = test_typecheck
  "contract C {
      receive() external view { }
  }"
  false

let%test "test_typecheck_receive_7" = test_typecheck
  "contract C {
      uint x;
      receive() payable external { x += msg.value; }
  }"
  true

(* fallback() must be external, payable or non-payable, with no parameters and no return values *)

let%test "test_typecheck_fallback_1" = test_typecheck
  "contract C { uint x; fallback() external { x += 1; } }"
  true

let%test "test_typecheck_fallback_2" = test_typecheck
  "contract C { uint x; fallback() external payable { x += msg.value; } }"
  true

let%test "test_typecheck_fallback_3" = test_typecheck
  "contract C { fallback() public { } }"
  false

let%test "test_typecheck_fallback_4" = test_typecheck
  "contract C { fallback(int x) external { } }"
  false

let%test "test_typecheck_fallback_5" = test_typecheck
  "contract C { fallback() external view { } }"
  false

let%test "test_typecheck_fallback_6" = test_typecheck
  "contract C { fallback() external returns (int) { return 1; } }"
  false

(* low-level calls *)

(* the contracts of the issue (with the canonical signature f(uint256)) *)
let%test "test_typecheck_lowcall_1" = test_typecheck
  "contract C {
    uint public x;
    fallback() external { x += 1; }
    function f(uint n) public { x += n; }
    function getX() public view returns(uint) { return x; }
  }"
  true

let%test "test_typecheck_lowcall_2" = test_typecheck
  "contract D {
    function foo(address a) public {
        (bool succ, ) = a.call(abi.encodeWithSignature(\"f(uint256)\", 51));
        require(succ);
    }
    function fie(address a) public payable {
        (bool succ, ) = a.call{value: 2}(abi.encodeWithSignature(\"f()\"));
        require(succ);
    }
  }"
  true

let%test "test_typecheck_lowcall_3" = test_typecheck
  "contract D {
    bool succ;
    function foo(address a) public { (succ, ) = a.call(\"\"); }
  }"
  true

(* a low-level call may modify the state: it cannot occur in view functions *)
let%test "test_typecheck_lowcall_4" = test_typecheck
  "contract D {
    function foo(address a) public view { (bool succ, ) = a.call(\"\"); }
  }"
  false

(* call is a member of address, not of contract types *)
let%test "test_typecheck_lowcall_5" = test_typecheck
  "contract D {
    D d;
    function foo() public { (bool succ, ) = d.call(\"\"); }
  }"
  false

let%test "test_typecheck_lowcall_6" = test_typecheck
  "contract D {
    uint succ;
    function foo(address a) public { (succ, ) = a.call(\"\"); }
  }"
  false

let%test "test_typecheck_lowcall_7" = test_typecheck
  "contract D {
    function foo(address a) public { (bool succ, ) = a.call{value: true}(\"\"); }
  }"
  false

(* the result of a low-level call is a tuple (bool, bytes) *)
let%test "test_typecheck_lowcall_8" = test_typecheck
  "contract D {
    bool succ;
    function foo(address a) public { succ = a.call(\"\"); }
  }"
  false

let%test "test_typecheck_lowcall_9" = test_typecheck
  "contract D {
    function foo(address a) public { (bool succ, ) = a.call(abi.encodeWithSignature(\"f(uint256)\", 1 / 2)); }
  }"
  false

let%test "test_typecheck_lowcall_10" = test_typecheck
  "contract D {
    bool constant succ = true;
    function foo(address a) public { (succ, ) = a.call(\"\"); }
  }"
  false

(* multiple return values *)

let%test "test_typecheck_decons_1" = test_typecheck
  "contract C {
    int x;
    bool b;
    function f() public view returns (int,bool) { return(x,b); }
    function g() public { int y; bool z; (y,z) = this.f(); x +=y; b = !z; }
  }"
  true

let%test "test_typecheck_decons_2" = test_typecheck
  "contract C {
    function f(uint n) public view returns (int,bool,address) { return(1,n > 0,msg.sender); }
    function g() public view returns (bool) { (int y, , address a) = this.f(3); (, bool z, ) = this.f(0); return z; }
  }"
  true

let%test "test_typecheck_decons_3" = test_typecheck
  "contract C {
    int x;
    bool b;
    function f() public view returns (int,bool) { return(x,b); }
    function g() public { (x,b) = this.f(); }
    function h() public view returns (int,bool) { return this.f(); }
  }"
  true

(* wrong number of components *)
let%test "test_typecheck_decons_4" = test_typecheck
  "contract C {
    function f() public pure returns (int,bool) { return(1,true); }
    function g() public view { int y; (y, , ) = this.f(); }
  }"
  false

let%test "test_typecheck_decons_5" = test_typecheck
  "contract C {
    function f() public pure returns (int,bool) { return(1,true); }
    function g() public view { int y; int z; (y,z) = this.f(); }
  }"
  false (* wrong type *)

let%test "test_typecheck_decons_6" = test_typecheck
  "contract C {
    function f() public pure returns (uint,bool) { return(1,true); }
    function g() public view { int y; bool z; (y,z) = this.f(); }
  }"
  false (* uint is not convertible to int *)

let%test "test_typecheck_decons_7" = test_typecheck
  "contract C {
    function f() internal pure returns (int,bool) { return(1,true); }
    function g() public view { (int y, bool z) = this.f(); }
  }"
  false (* f is not external *)

let%test "test_typecheck_decons_8" = test_typecheck
  "contract C {
    function f() public pure returns (int,bool) { return(1,true); }
    function g() public view { (int y, bool z) = this.h(); }
  }"
  false (* h does not exist *)

let%test "test_typecheck_decons_9" = test_typecheck
  "contract C {
    function f(int n) public pure returns (int,bool) { return(n,true); }
    function g() public view { (int y, bool z) = this.f(true); }
  }"
  false (* wrong argument type *)

let%test "test_typecheck_decons_10" = test_typecheck
  "contract C {
    int constant N = 1;
    function f() public pure returns (int,bool) { return(1,true); }
    function g() public { bool z; (N, z) = this.f(); }
  }"
  false (* N is constant *)

let%test "test_typecheck_decons_11" = test_typecheck
  "contract C {
    function f() public pure returns (int,int) { return(1,2); }
    function g() public view { int y; (y, y) = this.f(); }
  }"
  false (* y is assigned twice *)

let%test "test_typecheck_decons_12" = test_typecheck
  "contract C {
    function f() public pure returns (int,bool) { return(1,true); }
    function g() public view returns (int) { return this.f(); }
  }"
  false (* returning a pair from a function that returns one value *)

let%test "test_typecheck_decons_13" = test_typecheck
  "contract C {
    int x;
    function g() public { int y; int z; (y, z) = x; }
  }"
  false (* the right-hand side must be a function call *)

let%test "test_typecheck_decons_14" = test_typecheck
  "contract C {
    int x;
    function f() public pure returns (int,bool) { return(1,true); }
    function g() public view { (x, ) = this.f(); }
  }"
  false (* g writes x, so it cannot be view *)

(********************************************************************************
 function calls (the expected results coincide with those of solc)
 ********************************************************************************)

(* typechecks the first contract in cl, where the other ones are used to typecheck calls to their functions *)
let test_typecheck_with (cl : string list) (exp : bool) =
  let cl = List.map (fun s -> s |> parse_contract |> preprocess_contract) cl in
  match typecheck_contract ~others:cl (List.hd cl) with
    | Ok() -> exp
    | _ -> not exp

let%test "test_typecheck_funcall_1" = test_typecheck_with
  ["contract C {
    int x;
    function f() public view returns (uint) { return(x>0); }
}"]
  false (* returns a bool, but declared to return uint *)

let%test "test_typecheck_funcall_2" = test_typecheck_with
  ["contract C {
    int x;
    function f(int y) public { x = y; }
    function g() public { this.f(); }
}"]
  false (* too few arguments *)

let%test "test_typecheck_funcall_3" = test_typecheck_with
  ["contract C {
    uint x;
    function f() public pure returns(int) { return(1); }
    function g() public { bool b; b = this.f(); }
}"]
  false (* f returns int, but the caller expects bool *)

let%test "test_typecheck_funcall_4" = test_typecheck_with
  ["contract C {
    int x;
    bool b;
    function f() public view returns (int,bool) { return(x,b); }
    function g() public { int w; int y; bool z; (w,y,z) = this.f(); x +=y; b = !z; }
}"]
  false (* f returns a pair, but the assignment refers to a triple *)

let%test "test_typecheck_funcall_5" = test_typecheck_with
  ["contract C {
    int x;
    bool b;
    function f() public view returns (int,bool) { return(x,b); }
    function g() public { bool y; bool z; (y,z) = this.f(); }
}"]
  false (* the first component has the wrong type *)

let%test "test_typecheck_funcall_6" = test_typecheck_with
  ["contract C {
    int x;
    function f(int y) public { x = y; }
    function g() public { this.f(1, 2); }
}"]
  false (* too many arguments *)

let%test "test_typecheck_funcall_7" = test_typecheck_with
  ["contract C {
    int x;
    function f(int y) public { x = y; }
    function g() public { this.f(true); }
}"]
  false (* wrong argument type *)

let%test "test_typecheck_funcall_8" = test_typecheck_with
  ["contract C {
    int x;
    function f(int y) internal { x = y; }
    function g() public { this.f(1); }
}"]
  false (* internal functions cannot be called as this.f *)

let%test "test_typecheck_funcall_9" = test_typecheck_with
  ["contract C {
    function g() public { this.h(); }
}"]
  false (* undeclared function *)

let%test "test_typecheck_funcall_10" = test_typecheck_with
  ["contract C {
    function f() public { }
    function g(address a) public { a.f(); }
}"]
  false (* functions cannot be called on addresses *)

let%test "test_typecheck_funcall_11" = test_typecheck_with
  ["contract C {
    D d;
    function g() public { d.f(); }
}"]
  false (* undeclared contract *)

let%test "test_typecheck_funcall_12" = test_typecheck_with
  ["contract C {
    D d;
    function g() public { d.f(1); }
}"; "contract D {
    function f(bool b) public { }
}"]
  false (* wrong argument type in a call to another contract *)

let%test "test_typecheck_funcall_13" = test_typecheck_with
  ["contract C {
    D d;
    function g() public { bool b; b = d.f(); }
}"; "contract D {
    function f() public pure returns (uint) { return 1; }
}"]
  false (* wrong return type in a call to another contract *)

let%test "test_typecheck_funcall_14" = test_typecheck_with
  ["contract C {
    function f() public { }
    function g() public { this.f{value: 1}(); }
}"]
  false (* ETH sent to a non-payable function *)

let%test "test_typecheck_funcall_15" = test_typecheck_with
  ["contract C {
    function f() public { }
    function g() public { int y; y = this.f(); }
}"]
  false (* a function without return values used in an expression *)

let%test "test_typecheck_funcall_16" = test_typecheck_with
  ["contract C {
    function f() public pure returns (int,bool) { return (1, true); }
    function g() public view returns (int) { return this.f() + 1; }
}"]
  false (* a function with multiple return values used in an expression *)

let%test "test_typecheck_funcall_17" = test_typecheck_with
  ["contract C {
    D d;
    function g() public view { d.f(); }
}"; "contract D {
    uint x;
    function f() public { x = 1; }
}"]
  false (* a view function calling a non-view function *)

let%test "test_typecheck_funcall_18" = test_typecheck_with
  ["contract C {
    function g(address a) public { D d; d = D(a); }
}"; "contract D {
    receive() external payable { }
}"]
  false (* non-payable address converted to a contract that can receive ETH *)

let%test "test_typecheck_funcall_19" = test_typecheck_with
  ["contract C {
    D d;
    function g() public { payable(d).transfer(1); }
}"; "contract D {
    function f() public { }
}"]
  false (* payable(d), where d cannot receive ETH *)

let%test "test_typecheck_funcall_20" = test_typecheck_with
  ["contract C {
    function f(address a) public { }
    function g() public { this.f(this); }
}"]
  false (* this has a contract type, not address *)

let%test "test_typecheck_funcall_21" =
  (try test_typecheck_with ["contract C {
    receive() external payable { }
    function g() public { this.receive(); }
}"] false with _ -> true) (* receive cannot be called by name (syntax error) *)

let%test "test_typecheck_funcall_22" = test_typecheck_with
  ["contract C {
    D d;
    function g() public view returns (uint) { return d.f(2) + d.h(); }
}"; "contract D {
    uint x;
    function f(uint n) public view returns (uint) { return n + x; }
    function h() external pure returns (uint) { return 1; }
}"]
  true (* calls to view/pure functions of another contract *)

let%test "test_typecheck_funcall_23" = test_typecheck_with
  ["contract C {
    D d;
    uint x;
    function g() public payable { d.pay{value: msg.value}(); x = d.get(); }
    function h(address a) public { d = D(payable(a)); payable(d).transfer(1); }
}"; "contract D {
    uint public y;
    receive() external payable { }
    function pay() public payable { y = msg.value; }
    function get() public view returns (uint) { return y; }
}"]
  true (* payable calls, conversions, getters *)

let%test "test_typecheck_funcall_24" = test_typecheck_with
  ["contract C {
    int x;
    function f(int y) public { x = y; }
    function g(address a) public returns (address) { this.f(1); return address(this); }
}"]
  true (* address(this) *)
