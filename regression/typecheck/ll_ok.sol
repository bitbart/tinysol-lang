// expect: accept
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f(address a) public { (bool b, ) = a.call{value: 1}(abi.encodeWithSignature("g(uint256)", 2)); require(b); } }
