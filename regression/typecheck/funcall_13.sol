// expect: reject
// solc: Type uint256 is not implicitly convertible to expected type bool.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C {
    D d;
    function g() public { bool b; b = d.f(); }
}
contract D {
    function f() public pure returns (uint) { return 1; }
}
