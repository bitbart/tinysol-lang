// expect: accept
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract K { function g() public { } receive() external payable { } }
contract C { function f(address payable a) public { K(a).g(); } }
