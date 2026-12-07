// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import {Bank} from "./Bank_transfer.sol";

// The clients of Bank_call.t.sol, against the version of the bank that uses transfer.
// The receive() of a client only gets 2300 gas: the counterexamples of Bank_call.t.sol
// to assets-dec-onlyif-deposit, assets-inc-onlyif-withdraw, credit-dec-onlyif-withdraw
// and credit-inc-onlyif-deposit revert, while some credits can become frozen.

// a client whose receive() writes the storage: with transfer, it can deposit, but never withdraw
contract Client {
    Bank bank;
    uint public received;

    constructor(address b) { bank = Bank(b); }

    function deposit() public payable { bank.deposit{value: msg.value}(); }

    function withdraw(uint amt) public { bank.withdraw(amt); }

    receive() external payable { received += msg.value; }
}

// a client whose receive() reads two storage slots: whether it can withdraw
// depends on the actual gas cost (in the EVM, two cold reads exceed 2300 gas)
contract TwoReads {
    Bank bank;
    uint x;

    constructor(address b) { bank = Bank(b); }

    function deposit() public payable { bank.deposit{value: msg.value}(); }

    function withdraw(uint amt) public { bank.withdraw(amt); }

    receive() external payable { require(x == 0 && address(bank) != address(0)); }
}

// a client whose receive() reads one storage slot: in the EVM, it fits in 2300 gas
contract OneRead {
    Bank bank;

    constructor(address b) { bank = Bank(b); }

    function deposit() public payable { bank.deposit{value: msg.value}(); }

    function withdraw(uint amt) public { bank.withdraw(amt); }

    receive() external payable { require(address(bank) != address(0)); }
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

contract BankTransferTest is Test {
    Bank bank;
    address a = makeAddr("a");
    address b = makeAddr("b");

    function setUp() public {
        vm.deal(a, 100);
        vm.deal(b, 100);
        vm.prank(a);
        bank = new Bank();
    }

    function test_withdraw() public {
        vm.prank(a);
        bank.deposit{value: 20}();
        vm.prank(b);
        bank.deposit{value: 30}();

        vm.prank(a);
        vm.expectRevert();
        bank.withdraw(21);

        vm.prank(a);
        bank.withdraw(15);
        assertEq(a.balance, 95);
        assertEq(address(bank).balance, 35);
    }

    // a contract with an empty receive() can withdraw
    function test_withdraw_empty_receive() public {
        Puller p = new Puller(address(bank));
        vm.prank(a);
        p.deposit{value: 10}();
        p.pull(10);
        assertEq(address(p).balance, 10);
        assertEq(address(bank).balance, 0);
    }

    // assets-dec-onlyif-deposit, credit-inc-onlyif-deposit: the counterexamples revert,
    // because receive() cannot send ETH within 2300 gas
    function test_redepositor_reverts() public {
        Redepositor r = new Redepositor(address(bank));
        vm.deal(address(r), 10);
        vm.prank(address(r));
        bank.deposit{value: 5}();

        vm.prank(address(r));
        vm.expectRevert();
        bank.withdraw(5);
        assertEq(address(r).balance, 5);
        assertEq(address(bank).balance, 5);
    }

    // assets-inc-onlyif-withdraw: the counterexample reverts
    function test_forwarder_reverts() public {
        Forwarder f = new Forwarder(a);
        vm.deal(address(f), 10);
        vm.prank(address(f));
        bank.deposit{value: 10}();

        vm.prank(address(f));
        vm.expectRevert();
        bank.withdraw(10);
        assertEq(a.balance, 100);
    }

    // credit-dec-onlyif-withdraw: the counterexample reverts (the reentrant withdraw
    // writes the storage of the bank)
    function test_trigger_reverts() public {
        Puller p = new Puller(address(bank));
        Trigger t = new Trigger(address(p));
        vm.prank(a);
        p.deposit{value: 10}();
        vm.deal(address(t), 10);
        vm.prank(address(t));
        bank.deposit{value: 10}();

        vm.prank(address(t));
        vm.expectRevert();
        bank.withdraw(10);
        assertEq(address(p).balance, 0);
        assertEq(address(bank).balance, 20);
    }

    // credit-inc-onlyif-deposit (second counterexample): reverts
    function test_deposit_forwarder_reverts() public {
        Puller p = new Puller(address(bank));
        DepositForwarder t = new DepositForwarder(address(p));
        vm.deal(address(t), 10);
        vm.prank(address(t));
        bank.deposit{value: 10}();

        vm.prank(address(t));
        vm.expectRevert();
        bank.withdraw(10);
        assertEq(address(t).balance, 0);
        assertEq(address(bank).balance, 10);
    }

    // no-frozen-credits is violated: the credit of c can never be reduced, since every
    // withdraw of c reverts (the storage write in receive() exceeds 2300 gas), whatever
    // the gas limit of the transaction
    function test_frozen_storage_write() public {
        Client c = new Client(address(bank));
        vm.prank(a);
        c.deposit{value: 10}();

        vm.expectRevert();
        c.withdraw(10);
        vm.expectRevert();
        c.withdraw(1);
        assertEq(address(bank).balance, 10);
    }

    // gas-dependent: in the EVM, two cold storage reads exceed 2300 gas, so the credit is
    // frozen. The interpreter does not count gas, and lets the withdraw succeed
    // (known divergence: the semantics allows both outcomes)
    function test_frozen_two_reads() public {
        TwoReads c = new TwoReads(address(bank));
        vm.prank(a);
        c.deposit{value: 10}();

        vm.expectRevert();
        c.withdraw(10);
        assertEq(address(bank).balance, 10);
    }

    // gas-dependent: one cold storage read fits in 2300 gas, so the credit can be withdrawn.
    // The interpreter agrees, but the semantics also allows this withdraw to run out of gas
    function test_one_read_withdraws() public {
        OneRead c = new OneRead(address(bank));
        vm.prank(a);
        c.deposit{value: 10}();

        c.withdraw(10);
        assertEq(address(c).balance, 10);
        assertEq(address(bank).balance, 0);
    }
}
