// expect: accept
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { enum E { A, B } E e; function f(uint n) public { e = E(n); } }
