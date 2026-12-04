// expect: accept
// tinysol: reject  (internal calls are not supported)
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C {
    function f() internal pure returns (int) { return 1; }
    function g() public pure returns (int) { return f(); }
}
