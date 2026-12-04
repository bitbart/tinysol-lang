// expect: reject
// solc: Type int_const 1 is not implicitly convertible to expected type enum C.E.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { enum E { A, B } E e; function f() public { e = 1; } }
