// expect: reject
// solc: Type int_const -578...(70 digits omitted)...9969 is not implicitly convertible to expected type int256. Literal is too large to fit in int256.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { int y; function f() public { y = -57896044618658097711785492504343953926634992332820282019728792003956564819969; } }
