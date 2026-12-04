// expect: reject
// solc: Cannot write to immutable here: Immutable variables can only be initialized inline or assigned directly in the constructor.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { int immutable N; function f() public { N = 2; } }
