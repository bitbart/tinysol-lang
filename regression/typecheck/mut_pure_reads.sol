// expect: reject
// solc: Function declared as pure, but this expression (potentially) reads from the environment or state and thus requires "view".
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { int x; function f() public pure returns (int) { return x; } }
