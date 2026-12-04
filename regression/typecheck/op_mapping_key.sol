// expect: reject
// solc: Type uint256 is not implicitly convertible to expected type address.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { mapping (address => uint) m; function f(uint k) public view returns (uint) { return m[k]; } }
