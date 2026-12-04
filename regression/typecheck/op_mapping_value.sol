// expect: reject
// solc: Type int_const 1 is not implicitly convertible to expected type bool.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { mapping (uint => bool) m; function f(uint k) public { m[k] = 1; } }
