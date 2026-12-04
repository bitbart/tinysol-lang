// expect: reject
// solc: Type uint256 is not implicitly convertible to expected type int256.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { int x; function f(uint a) public { x = a; } }
