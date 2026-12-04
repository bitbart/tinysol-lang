// expect: reject
// solc: Explicit type conversion not allowed from "int_const -1" to "uint256".
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { uint x; function f() public { x = uint(-1); } }
