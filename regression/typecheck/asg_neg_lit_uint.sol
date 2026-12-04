// expect: reject
// solc: Type int_const -1 is not implicitly convertible to expected type uint256. Cannot implicitly convert signed literal to unsigned type.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { uint x; function f() public { x = -1; } }
