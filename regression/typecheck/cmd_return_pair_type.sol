// expect: reject
// solc: Return argument type tuple(bool,int_const 1) is not implicitly convertible to expected type tuple(int256,bool).
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f() public pure returns (int, bool) { return (true, 1); } }
