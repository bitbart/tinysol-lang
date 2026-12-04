// expect: reject
// solc: Type tuple(int256,bool) is not implicitly convertible to expected type tuple(bool,bool).
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C {
    int x;
    bool b;
    function f() public view returns (int,bool) { return(x,b); }
    function g() public { bool y; bool z; (y,z) = this.f(); }
}
