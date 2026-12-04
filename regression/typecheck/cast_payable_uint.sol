// expect: reject
// solc: Explicit type conversion not allowed from "uint256" to "address payable".
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f(uint a) public pure returns (address) { return payable(a); } }
