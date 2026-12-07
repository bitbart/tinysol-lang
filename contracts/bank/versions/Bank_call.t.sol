// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import {Bank} from "./Bank_call.sol";

// a client contract of the bank. Its receive() writes the storage (this is possible
// because withdraw uses a low-level call, which forwards all the gas: with transfer,
// it would revert), and possibly re-enters withdraw
contract Client {
    Bank bank;
    uint public received;
    uint public reenter;    // number of reentrant calls to withdraw
    uint amount;

    constructor(address b) { bank = Bank(b); }

    function deposit() public payable { bank.deposit{value: msg.value}(); }

    function withdraw(uint amt, uint n) public {
        amount = amt;
        reenter = n;
        bank.withdraw(amt);
    }

    receive() external payable {
        received += msg.value;
        if (reenter > 0) {
            reenter -= 1;
            bank.withdraw(amount);
        }
    }
}

// a client contract that cannot receive ETH
contract NoReceive {
    Bank bank;

    constructor(address b) { bank = Bank(b); }

    function deposit() public payable { bank.deposit{value: msg.value}(); }

    function withdraw(uint amt) public { bank.withdraw(amt); }
}

// a client contract that, when it receives ETH, deposits all its balance in the bank
contract Redepositor {
    Bank bank;

    constructor(address b) { bank = Bank(b); }

    receive() external payable {
        bank.deposit{value: address(this).balance}();
    }
}

// a client contract that forwards the ETH it receives to a given address
contract Forwarder {
    address dst;

    constructor(address d) { dst = d; }

    receive() external payable {
        payable(dst).transfer(msg.value);
    }
}

// a client contract where anyone can trigger a withdraw
contract Puller {
    Bank bank;

    constructor(address b) { bank = Bank(b); }

    function deposit() public payable { bank.deposit{value: msg.value}(); }

    function pull(uint amt) public { bank.withdraw(amt); }

    receive() external payable { }
}

// a client contract that, when it receives ETH, makes a Puller withdraw
contract Trigger {
    Puller p;

    constructor(address p_) { p = Puller(payable(p_)); }

    receive() external payable { p.pull(5); }
}

// a client contract that, when it receives ETH, deposits it in the bank on behalf of a Puller
contract DepositForwarder {
    Puller p;

    constructor(address p_) { p = Puller(payable(p_)); }

    receive() external payable { p.deposit{value: msg.value}(); }
}

contract BankTest is Test {
    Bank bank;
    address a = makeAddr("a");
    address b = makeAddr("b");

    function setUp() public {
        vm.deal(a, 100);
        vm.deal(b, 100);
        vm.prank(a);
        bank = new Bank();
    }

    function test_deposit() public {
        vm.prank(a);
        bank.deposit{value: 20}();
        assertEq(a.balance, 80);
        assertEq(b.balance, 100);
        assertEq(address(bank).balance, 20);

        vm.prank(b);
        bank.deposit{value: 30}();
        assertEq(a.balance, 80);
        assertEq(b.balance, 70);
        assertEq(address(bank).balance, 50);
    }

    function test_withdraw() public {
        vm.prank(a);
        bank.deposit{value: 20}();
        vm.prank(b);
        bank.deposit{value: 30}();

        // cannot withdraw more than the credit
        vm.prank(a);
        vm.expectRevert();
        bank.withdraw(21);

        vm.prank(a);
        bank.withdraw(15);
        assertEq(a.balance, 95);
        assertEq(b.balance, 70);
        assertEq(address(bank).balance, 35);

        vm.prank(b);
        bank.withdraw(30);
        assertEq(a.balance, 95);
        assertEq(b.balance, 100);
        assertEq(address(bank).balance, 5);
    }

    function test_withdraw_zero() public {
        vm.prank(a);
        bank.deposit{value: 20}();
        vm.prank(a);
        vm.expectRevert();
        bank.withdraw(0);
    }

    // the low-level call executes the receive() of the client, which can write the storage
    function test_withdraw_contract() public {
        Client c = new Client(address(bank));
        vm.prank(a);
        c.deposit{value: 20}();
        assertEq(address(bank).balance, 20);

        c.withdraw(15, 0);
        assertEq(c.received(), 15);
        assertEq(address(c).balance, 15);
        assertEq(address(bank).balance, 5);
    }

    // if the call fails, withdraw reverts, and the credit is not decreased
    function test_withdraw_rejected() public {
        NoReceive c = new NoReceive(address(bank));
        vm.prank(a);
        c.deposit{value: 20}();

        vm.expectRevert();
        c.withdraw(10);
        assertEq(address(bank).balance, 20);
        assertEq(address(c).balance, 0);

        // the credit is still 20
        vm.expectRevert();
        c.withdraw(21);
    }

    // reentrancy: since the credit is decreased before the call, a client can only
    // withdraw its own credit, also through reentrant calls
    function test_reentrancy() public {
        Client c = new Client(address(bank));
        vm.prank(a);
        c.deposit{value: 10}();
        vm.prank(b);
        bank.deposit{value: 50}();

        // withdraw 5, and then 5 more from receive()
        c.withdraw(5, 1);
        assertEq(c.received(), 10);
        assertEq(address(c).balance, 10);
        assertEq(address(bank).balance, 50);
    }

    // a reentrant withdraw that exceeds the credit makes the whole withdraw revert
    function test_reentrancy_exceeds_credit() public {
        Client c = new Client(address(bank));
        vm.prank(a);
        c.deposit{value: 10}();
        vm.prank(b);
        bank.deposit{value: 50}();

        vm.expectRevert();
        c.withdraw(5, 2);
        assertEq(c.received(), 0);
        assertEq(address(c).balance, 0);
        assertEq(address(bank).balance, 60);

        // b can still withdraw all its credit
        vm.prank(b);
        bank.withdraw(50);
        assertEq(b.balance, 100);
    }

    // Counterexample to the property `assets-dec-onlyif-deposit`:
    //   if the ETH balance of a user A is decreased after a transaction (of the Bank contract),
    //   then that transaction must be a `deposit` where A is the sender.
    //
    // Here A is a contract whose `receive()` deposits in the bank more than it receives:
    // the balance of A decreases in a `withdraw` transaction.
    // (With `transfer`, the property would hold: the `receive()` of A would only get 2300 gas,
    // which do not suffice to deposit.)
    function test_assets_dec_onlyif_deposit_violated() public {
        Redepositor r = new Redepositor(address(bank));
        vm.deal(address(r), 10);
        vm.prank(address(r));
        bank.deposit{value: 5}();
        assertEq(address(r).balance, 5);

        // the transaction is a withdraw, but the balance of A decreases (from 5 to 0)
        vm.prank(address(r));
        bank.withdraw(5);
        assertEq(address(r).balance, 0);
        assertEq(address(bank).balance, 10);
    }

    // Counterexample to the property assets-inc-onlyif-withdraw:
    //   if the ETH balance of a user A is increased after a transaction (of the Bank contract),
    //   then that transaction must be a withdraw where A is the sender.
    // Here a contract f withdraws, and its receive() forwards the ETH to A:
    // the balance of A increases in a withdraw transaction where A is not the sender.
    // (With transfer, the property would hold: the receive() of f would only get 2300 gas,
    // which do not suffice to send ETH.)
    function test_assets_inc_onlyif_withdraw_violated() public {
        Forwarder f = new Forwarder(a);
        vm.deal(address(f), 10);
        vm.prank(address(f));
        bank.deposit{value: 10}();
        assertEq(a.balance, 100);

        // the transaction is a withdraw of f, but the balance of a increases (from 100 to 110)
        vm.prank(address(f));
        bank.withdraw(10);
        assertEq(a.balance, 110);
        assertEq(address(f).balance, 0);
        assertEq(address(bank).balance, 0);
    }

    // Counterexample to the property credit-dec-onlyif-withdraw:
    //   if the credit of a user A is decreased after a transaction (of the Bank contract),
    //   then that transaction must be a withdraw where A is the sender.
    // Here A is a contract p, and the transaction is a withdraw of another contract t,
    // whose receive() makes p withdraw: the credit of p decreases.
    // (With transfer, the property would hold: the receive() of t would only get 2300 gas,
    // which do not suffice to update the credit of p.)
    function test_credit_dec_onlyif_withdraw_violated() public {
        Puller p = new Puller(address(bank));
        Trigger t = new Trigger(address(p));
        vm.prank(a);
        p.deposit{value: 10}();
        vm.deal(address(t), 10);
        vm.prank(address(t));
        bank.deposit{value: 10}();

        // the transaction is a withdraw of t, but the credit of p decreases (from 10 to 5)
        vm.prank(address(t));
        bank.withdraw(10);
        assertEq(address(t).balance, 10);
        assertEq(address(p).balance, 5);
        assertEq(address(bank).balance, 5);

        // the credit of p is now 5
        vm.expectRevert();
        p.pull(6);
        p.pull(5);
        assertEq(address(p).balance, 10);
        assertEq(address(bank).balance, 0);
    }

    // Counterexample to the property credit-inc-onlyif-deposit:
    //   if the credit of a user A is increased after a transaction (of the Bank contract),
    //   then that transaction must be a deposit where A is the sender.
    // Here A is a contract whose receive() deposits in the bank all its balance:
    // the credit of A increases in a withdraw transaction.
    // (With transfer, the property would hold: the receive() of A would only get 2300 gas,
    // which do not suffice to deposit.)
    function test_credit_inc_onlyif_deposit_violated() public {
        Redepositor r = new Redepositor(address(bank));
        vm.deal(address(r), 10);
        vm.prank(address(r));
        bank.deposit{value: 5}();

        // the transaction is a withdraw, but the credit of A increases (from 5 to 10)
        vm.prank(address(r));
        bank.withdraw(5);
        assertEq(address(r).balance, 0);
        assertEq(address(bank).balance, 10);

        // the credit of A is now 10
        vm.prank(address(r));
        vm.expectRevert();
        bank.withdraw(11);
        vm.prank(address(r));
        bank.withdraw(10);
    }

    // Another counterexample to credit-inc-onlyif-deposit, where A is not the sender:
    // A is a contract p, and the transaction is a withdraw of another contract t,
    // whose receive() deposits the received ETH on behalf of p: the credit of p increases.
    function test_credit_inc_onlyif_deposit_violated_2() public {
        Puller p = new Puller(address(bank));
        DepositForwarder t = new DepositForwarder(address(p));
        vm.deal(address(t), 10);
        vm.prank(address(t));
        bank.deposit{value: 10}();

        // the transaction is a withdraw of t, but the credit of p increases (from 0 to 10)
        vm.prank(address(t));
        bank.withdraw(10);
        assertEq(address(t).balance, 0);
        assertEq(address(bank).balance, 10);

        // the credit of p is now 10
        vm.expectRevert();
        p.pull(11);
        p.pull(10);
        assertEq(address(p).balance, 10);
        assertEq(address(bank).balance, 0);
    }
}
