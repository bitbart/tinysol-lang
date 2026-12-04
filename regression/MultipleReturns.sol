// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract MultipleReturns {
    int public x;
    bool public b;
    uint public u;
    address public a;

    function set(int x_, bool b_) public { x = x_; b = b_; }

    function f() public view returns (int, bool) { return (x, b); }

    function h(int n, bool c) public pure returns (int, bool) { return (n + 1, !c); }

    function three(uint n) public view returns (uint, address, bool) { return (n * 2, msg.sender, n > 10); }

    // returns the values returned by another function
    function fwd() public view returns (int, bool) { return this.f(); }

    // terminates without return: returns the default values
    function noret() public pure returns (int, bool) { }

    function rev() public pure returns (int, bool) { require(false); return (1, true); }

    // the example of the issue: destructuring into local variables
    function g() public { int y; bool z; (y, z) = this.f(); x += y; b = !z; }

    // destructuring declaration
    function declForm() public { (int y, bool z) = this.h(10, true); x = y; b = z; }

    // empty components
    function skipComponents() public {
        (, bool z) = this.h(0, false);
        b = z;
        (int y, ) = this.h(41, false);
        x = y;
    }

    // destructuring into state variables
    function toState() public { (x, b) = this.h(7, true); }

    function threeVals() public { (u, a, ) = this.three(21); }

    function fromFwd() public { (x, b) = this.fwd(); }

    function fromNoret() public { x = 5; b = true; (x, b) = this.noret(); }

    // a function of another contract
    function fromOther(address o) public { (x, b) = Other(o).f(); }

    function fromRev() public { x = 5; (x, b) = this.rev(); }
}

contract Other {
    function f() public pure returns (int, bool) { return (-3, true); }
}
