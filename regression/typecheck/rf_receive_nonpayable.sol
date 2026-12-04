// expect: reject
// solc: Receive ether function must be payable, but is "nonpayable".
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { receive() external { } }
