// expect: reject
// solc: Type int_const 1157...(70 digits omitted)...9936 is not implicitly convertible to expected type uint256. Literal is too large to fit in uint256.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { uint x; function f() public { x = 115792089237316195423570985008687907853269984665640564039457584007913129639935 + 1; } }
