// expect: reject
// solc: Explicit type conversion not allowed from "bool" to "enum C.E".
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { enum E { A, B } E e; function f(bool b) public { e = E(b); } }
