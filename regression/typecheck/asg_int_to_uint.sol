// expect: reject
// solc: Type int256 is not implicitly convertible to expected type uint256.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { uint x; function f(int a) public { x = a; } }
