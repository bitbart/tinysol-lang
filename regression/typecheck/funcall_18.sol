// expect: reject
// solc: Explicit type conversion not allowed from non-payable "address" to "contract D", which has a payable fallback function.
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C {
    function g(address a) public { D d; d = D(a); }
}
contract D {
    receive() external payable { }
}
