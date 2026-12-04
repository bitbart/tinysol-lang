// expect: reject
// solc: Built-in binary operator + cannot be applied to types tuple(int256,bool) and int_const 1.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C {
    function f() public pure returns (int,bool) { return (1, true); }
    function g() public view returns (int) { return this.f() + 1; }
}
