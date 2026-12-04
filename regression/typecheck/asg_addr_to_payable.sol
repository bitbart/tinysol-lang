// expect: reject
// solc: Type address is not implicitly convertible to expected type address payable.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C { address payable x; function f(address a) public { x = a; } }
