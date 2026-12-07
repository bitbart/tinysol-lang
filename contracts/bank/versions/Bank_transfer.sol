//SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

// as Bank_call.sol, but withdraw sends ETH with transfer, which forwards only
// 2300 gas to the receive() of the recipient
contract Bank {
    mapping (address user => uint credit) credits;

    function deposit() public payable {
        credits[msg.sender] += msg.value;
    }

    function withdraw(uint amount) public {
        require(amount > 0);
        require(amount <= credits[msg.sender]);

        credits[msg.sender] -= amount;

        payable(msg.sender).transfer(amount);
    }
}
