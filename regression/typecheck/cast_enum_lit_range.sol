// expect: reject
// solc: Explicit type conversion not allowed from "int_const 2" to "enum C.E".
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { enum E { A, B } E e; function f() public { e = E(2); } }
