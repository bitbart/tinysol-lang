// expect: accept
// tinysol: reject  (selfdestruct in the constructor is not supported: since Cancun, the contract would be deleted)
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { constructor() { selfdestruct(payable(msg.sender)); } }
