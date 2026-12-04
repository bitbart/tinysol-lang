// expect: reject
// solc: Member "call" not found or not visible after argument-dependent lookup in contract D. Use "address(d).call" to access this address member.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { D d; function f() public { (bool b, ) = d.call(""); } } contract D { }
