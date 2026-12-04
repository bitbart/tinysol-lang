// expect: reject
// solc: Explicit type conversion not allowed from "bool" to "int256".
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f(bool b) public pure returns (int) { return int(b); } }
