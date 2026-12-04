// expect: reject
// solc: Uninitialized "constant" variable.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { int constant N; }
