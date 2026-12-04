// expect: reject
// solc: Type bool is not implicitly convertible to expected type int256.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f(address a) public { (int b, ) = a.call(""); } }
