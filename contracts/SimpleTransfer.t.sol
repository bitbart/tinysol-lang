// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import {SimpleTransfer} from "./SimpleTransfer.sol";

contract SimpleTransferTest is Test {
    SimpleTransfer c;
    address a = makeAddr("a");   // owner
    address b = makeAddr("b");   // recipient
    address m = makeAddr("m");   // someone else

    function setUp() public {
        vm.deal(a, 100);
        vm.deal(m, 10);
        vm.prank(a);
        c = new SimpleTransfer(b);
    }

    function test_scenario() public {
        assertEq(address(c).balance, 0);
        assertEq(a.balance, 100);

        vm.prank(a);
        c.deposit{value: 10}();
        assertEq(address(c).balance, 10);
        assertEq(a.balance, 90);

        // only the owner can deposit
        vm.prank(m);
        vm.expectRevert();
        c.deposit{value: 10}();
        assertEq(address(c).balance, 10);
        assertEq(m.balance, 10);

        // only the recipient can withdraw
        vm.prank(a);
        vm.expectRevert();
        c.withdraw(3);

        vm.prank(b);
        c.withdraw(3);
        assertEq(address(c).balance, 7);
        assertEq(a.balance, 90);
        assertEq(b.balance, 3);

        // the contract must keep at least 1 wei
        vm.prank(b);
        vm.expectRevert();
        c.withdraw(7);

        vm.prank(b);
        c.withdraw(6);
        assertEq(address(c).balance, 1);
        assertEq(a.balance, 90);
        assertEq(b.balance, 9);

        vm.prank(a);
        vm.expectRevert();
        c.withdraw(8);

        vm.prank(b);
        vm.expectRevert();
        c.withdraw(1);
    }
}
