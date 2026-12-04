// expect: reject
// solc: Identifier already declared.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { enum E { A } enum E { B } }
