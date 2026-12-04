// expect: reject
// solc: Type tuple(int256,bool) is not implicitly convertible to expected type tuple(int256,int256,bool).
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C {
    int x;
    bool b;
    function f() public view returns (int,bool) { return(x,b); }
    function g() public { int w; int y; bool z; (w,y,z) = this.f(); x +=y; b = !z; }
}
