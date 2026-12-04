// expect: reject
// solc: Different number of arguments in return statement than in returns declaration.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f() public pure { return 1; } }
