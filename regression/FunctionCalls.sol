// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

// Calls between contracts (formerly the legacy tests regression/fun1 ... fun10).

// fun1: a call to another contract
contract Counter {
    uint public x;
    int public y;
    constructor() payable { x = msg.value; }
    function f() public { x += 1; y = -2; }
}

contract CounterCaller {
    Counter c;
    constructor(address a) { c = Counter(a); }
    function g() public { c.f(); }
}

// fun2: return within a nested block
contract NestedReturn {
    function f() public pure returns (uint) { { return 2; } }
}

contract NestedReturnCaller {
    NestedReturn c;
    uint public x;
    constructor(address a) { c = NestedReturn(a); }
    function g() public { x = c.f(); }
}

// fun3: the local variables of the caller are not affected by the callee
// (which has a state variable with the same name)
contract Shadow {
    uint public x;
    constructor() { x = 5; }
    function f() public { x = 7; }
}

contract ShadowCaller {
    Shadow c;
    uint public y;
    constructor(address a) { c = Shadow(a); }
    function g() public { { uint x; x = 1; c.f(); y = x; } }
}

// fun4: a callback (B.g calls A.f, which calls B.h)
contract CallbackA {
    CallbackB b;
    uint public x;
    constructor() { x = 5; }
    function setB(address a) public { b = CallbackB(a); }
    function f() public { x = b.h(); }
}

contract CallbackB {
    CallbackA a;
    uint public y;
    constructor(address a_) { a = CallbackA(a_); }
    function g() public { a.f(); y = 1; }
    function h() public pure returns (uint) { return 7; }
}

// fun5: recursion through external calls
contract Factorial {
    function fact(uint n) public view returns (uint) {
        return (n == 0) ? 1 : (n * this.fact(n - 1));
    }
}

contract FactorialCaller {
    Factorial c;
    uint public y;
    constructor(address a) { c = Factorial(a); }
    function g(uint x) public { y = c.fact(x); }
}

// fun6: mutual recursion, transferring 1 wei at each step until the balance of PingPongD is 0
contract PingPongC {
    PingPongD d;
    function setD(address a) public { d = PingPongD(a); }
    function f() public payable { if (address(d).balance > 0) d.g(); }
}

contract PingPongD {
    PingPongC c;
    constructor(address a) payable { c = PingPongC(a); }
    function g() public { c.f{value: 1}(); }
}

// fun7: a call to a payable function, with arguments
contract Payee {
    uint public x;
    function f(uint amt) public payable { x = amt; }
}

contract Payer {
    Payee c;
    constructor(address a) payable { c = Payee(a); }
    function dp(uint amt) public { c.f{value: amt}(amt); }
}

// fun8: a payable function whose result depends on msg.value (with int/uint conversions)
contract IntPayee {
    uint public y;
    function f(int z) public payable returns (int) {
        y = uint(z) + 1;
        return z + 1 + int(msg.value);
    }
}

contract IntPayer {
    IntPayee c;
    uint public x;
    constructor(address a) payable { c = IntPayee(a); }
    function g() public { x = uint(c.f{value: 2}(1)); }
}

// fun9: sending ETH to a contract whose receive() writes the storage:
// transfer reverts (2300 gas), while a low-level call succeeds
contract Receiver {
    uint public x;
    receive() external payable { x += 1; }
}

// fun10: sending ETH to a contract whose receive() calls back the sender,
// which writes its storage: as above, transfer reverts, while a low-level call succeeds
contract Bouncer {
    Sender s;
    constructor(address a) { s = Sender(a); }
    receive() external payable { this.h(); }
    function h() external { s.g(); }
}

contract Sender {
    uint public x;
    constructor() payable { }
    function sendTransfer(address a) public { payable(a).transfer(1); }
    function sendCall(address a) public { (bool ok, ) = a.call{value: 1}(""); require(ok); }
    function g() public { x += 1; }
}
