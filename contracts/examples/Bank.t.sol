// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import {Bank} from "./Bank.sol";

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
}
