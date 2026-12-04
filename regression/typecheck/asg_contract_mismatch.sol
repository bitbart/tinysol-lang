// expect: reject
// solc: Type address is not implicitly convertible to expected type contract D.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { D d; function f(address a) public { d = a; } } contract D { }
