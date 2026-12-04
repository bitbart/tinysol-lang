// expect: reject
// solc: Explicit type conversion not allowed from "int_const 5789...(69 digits omitted)...9968" to "int256".
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { int y; function f() public { y = int(57896044618658097711785492504343953926634992332820282019728792003956564819968); } }
