// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import {Bank} from "./Bank_call_noreq.sol";

// Tests of the version of the bank that ignores the result of the low-level call.
// Property credits-dec-onlyif-eth-sent: if the sum of the credits decreases by n in a
// transaction, then the ETH balance of the bank decreases by n.
// It holds in Bank_call and Bank_transfer (a failed send reverts withdraw), but not here.
// See also Bank_call_noreq_gas.t.sol, where the call fails because it runs out of gas.

// a client whose receive() writes the storage
contract Client {
    Bank bank;
    uint public received;

    constructor(address b) { bank = Bank(b); }

    function deposit() public payable { bank.deposit{value: msg.value}(); }

    function withdraw(uint amt) public { bank.withdraw(amt); }

    receive() external payable { received += msg.value; }
}

// a client contract that cannot receive ETH
contract NoReceive {
    Bank bank;

    constructor(address b) { bank = Bank(b); }

    function deposit() public payable { bank.deposit{value: msg.value}(); }

    function withdraw(uint amt) public { bank.withdraw(amt); }
}

contract BankCallNoreqTest is Test {
    Bank bank;
    address a = makeAddr("a");

    function setUp() public {
        vm.deal(a, 100);
        vm.prank(a);
        bank = new Bank();
    }

    function test_withdraw_eoa() public {
        vm.prank(a);
        bank.deposit{value: 20}();
        vm.prank(a);
        bank.withdraw(15);
        assertEq(a.balance, 95);
        assertEq(address(bank).balance, 5);
    }

    // with enough gas, the receive() of the client is executed
    function test_withdraw_contract() public {
        Client c = new Client(address(bank));
        vm.prank(a);
        c.deposit{value: 10}();
        c.withdraw(10);
        assertEq(c.received(), 10);
        assertEq(address(bank).balance, 0);
    }

    // Counterexample to credits-dec-onlyif-eth-sent, independent of gas: the client rejects
    // the ETH, withdraw succeeds anyway, the credit is lost and the ETH stays in the bank
    function test_lost_credit_no_receive() public {
        NoReceive c = new NoReceive(address(bank));
        vm.prank(a);
        c.deposit{value: 10}();

        c.withdraw(10);
        assertEq(address(c).balance, 0);
        assertEq(address(bank).balance, 10);

        // the credit of c is now 0
        vm.expectRevert();
        c.withdraw(1);
    }
}
