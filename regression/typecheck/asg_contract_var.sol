// expect: accept
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { D d; function f(address a) public { d = D(a); } } contract D { }
