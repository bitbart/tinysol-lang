// expect: reject
// solc: Built-in binary operator == cannot be applied to types enum C.E and int_const 0. No matching user-defined operator found.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { enum E { A, B } E e; function f() public view returns (bool) { return e == 0; } }
