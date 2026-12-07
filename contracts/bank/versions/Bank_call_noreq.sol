//SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

// as Bank_call.sol, but withdraw ignores the result of the low-level call:
// if the call fails, the credit is decreased anyway, and the ETH stays in the bank
contract Bank {
    mapping (address user => uint credit) credits;

    function deposit() public payable {
        credits[msg.sender] += msg.value;
    }

    function withdraw(uint amount) public {
        require(amount > 0);
        require(amount <= credits[msg.sender]);

        credits[msg.sender] -= amount;

        (bool ok,) = msg.sender.call{value: amount}("");
    }
}
