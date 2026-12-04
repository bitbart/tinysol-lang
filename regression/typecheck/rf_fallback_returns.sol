// expect: reject
// solc: Fallback function either has to have the signature "fallback()" or "fallback(bytes calldata) returns (bytes memory)".
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { fallback() external returns (uint) { return 1; } }
