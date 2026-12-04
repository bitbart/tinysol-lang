// expect: reject
// solc: Built-in binary operator < cannot be applied to types uint256 and int_const 1157...(70 digits omitted)...9936.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { function f(uint a) public pure returns (bool) { return a < 115792089237316195423570985008687907853269984665640564039457584007913129639936; } }
