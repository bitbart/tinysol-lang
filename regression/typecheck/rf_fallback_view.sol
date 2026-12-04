// expect: reject
// solc: Fallback function must be payable or non-payable, but is "view".
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { fallback() external view { } }
