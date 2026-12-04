// expect: reject
// solc: Member "C" not found or not visible after argument-dependent lookup in type(enum C.E).
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { enum E { A, B } E e; function f() public { e = E.C; } }
