// expect: accept
// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

contract C {
    D d;
    uint x;
    function g() public payable { d.pay{value: msg.value}(); x = d.get(); }
    function h(address a) public { d = D(payable(a)); payable(d).transfer(1); }
}
contract D {
    uint public y;
    receive() external payable { }
    function pay() public payable { y = msg.value; }
    function get() public view returns (uint) { return y; }
}
