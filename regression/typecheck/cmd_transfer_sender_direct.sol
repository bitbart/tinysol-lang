// expect: reject
// solc: "send" and "transfer" are only available for objects of type "address payable", not "address".
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f() public { msg.sender.transfer(1); } }
