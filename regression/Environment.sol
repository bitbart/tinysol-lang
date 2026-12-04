// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

// msg.sender, msg.value, balances and block.number, also in nested calls.
contract Env {
    address public sender;
    uint public amount;
    uint public balanceDuring;
    uint public blockNum;
    Env public other;

    function setOther(address a) public { other = Env(a); }

    // records the environment of the call
    function record() public payable {
        sender = msg.sender;
        amount = msg.value;
        balanceDuring = address(this).balance;
        blockNum = block.number;
    }

    // calls other.record, forwarding v wei
    function forward(uint v) public payable { other.record{value: v}(); }

    // the balance of an address
    function balanceOf(address a) public view returns (uint) { return a.balance; }

    function pay(address payable a, uint v) public { a.transfer(v); }
}

// a contract that reverts after having called another contract and transferred ETH:
// all the effects (also those of the callee) are undone
contract Reverter {
    Env e;
    uint public x;
    constructor(address a) payable { e = Env(a); }
    function f(bool fail) public {
        x = 1;
        e.record{value: 1}();
        require(!fail);
    }
}
