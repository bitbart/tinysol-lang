// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import {Crowdfund} from "./Crowdfund.sol";

// owners that are contracts: transfer() executes their receive()
contract GoodOwner {
    receive() external payable { }
}

contract BadOwner {
    uint received;
    receive() external payable { received += msg.value; }
}

contract CrowdfundTest is Test {
    Crowdfund cf;
    address o = makeAddr("o");   // owner
    address a = makeAddr("a");   // donor
    address b = makeAddr("b");   // donor
    address c = makeAddr("c");   // not a donor

    // donations are accepted until block 10, the goal is 100 wei
    function setUp() public {
        vm.deal(a, 100);
        vm.deal(b, 100);
        vm.deal(c, 100);
        cf = new Crowdfund(payable(o), 10, 100);
    }

    function test_success() public {
        vm.prank(a);
        cf.donate{value: 60}();
        vm.prank(b);
        cf.donate{value: 30}();
        vm.prank(a);
        cf.donate{value: 10}();
        assertEq(address(cf).balance, 100);
        assertEq(a.balance, 30);
        assertEq(b.balance, 70);

        // too early to withdraw
        vm.roll(10);
        vm.expectRevert();
        cf.withdraw();

        vm.roll(11);
        // the goal has been reached: no refunds
        vm.prank(a);
        vm.expectRevert();
        cf.reclaim();

        // anyone can trigger the withdrawal, but the funds go to the owner
        vm.prank(c);
        cf.withdraw();
        assertEq(o.balance, 100);
        assertEq(address(cf).balance, 0);
        assertEq(c.balance, 100);
    }

    function test_failure() public {
        vm.prank(a);
        cf.donate{value: 40}();
        vm.prank(b);
        cf.donate{value: 20}();
        assertEq(address(cf).balance, 60);

        // too early to reclaim
        vm.prank(a);
        vm.expectRevert();
        cf.reclaim();

        vm.roll(11);
        // the goal has not been reached: the owner cannot withdraw
        vm.prank(o);
        vm.expectRevert();
        cf.withdraw();

        // donors get back exactly what they donated, only once
        vm.prank(a);
        cf.reclaim();
        assertEq(a.balance, 100);
        assertEq(address(cf).balance, 20);

        vm.prank(a);
        vm.expectRevert();
        cf.reclaim();

        vm.prank(b);
        cf.reclaim();
        assertEq(b.balance, 100);
        assertEq(address(cf).balance, 0);

        // non-donors get nothing
        vm.prank(c);
        vm.expectRevert();
        cf.reclaim();
        assertEq(o.balance, 0);
    }

    function test_donation_deadline() public {
        // block 10 is the last one for donations
        vm.roll(10);
        vm.prank(a);
        cf.donate{value: 1}();
        assertEq(address(cf).balance, 1);

        vm.roll(11);
        vm.prank(a);
        vm.expectRevert();
        cf.donate{value: 1}();
        assertEq(address(cf).balance, 1);
        assertEq(a.balance, 99);
    }

    // donations may exceed the goal; the owner gets everything
    function test_goal_exceeded() public {
        vm.prank(a);
        cf.donate{value: 100}();
        vm.prank(b);
        cf.donate{value: 50}();

        vm.roll(20);
        cf.withdraw();
        assertEq(o.balance, 150);

        // now the balance (0) is below the goal, and the donations of a are
        // still recorded: reclaim passes all the checks, but the transfer
        // fails since the contract is empty
        vm.prank(a);
        vm.expectRevert();
        cf.reclaim();
    }

    // a donation of 0 wei does not make the sender a donor
    function test_zero_donation() public {
        vm.prank(c);
        cf.donate{value: 0}();
        vm.roll(11);
        vm.prank(c);
        vm.expectRevert();
        cf.reclaim();
    }

    // an owner contract with a cheap receive() gets the funds
    function test_owner_contract() public {
        GoodOwner g = new GoodOwner();
        Crowdfund cf2 = new Crowdfund(payable(address(g)), 10, 100);
        vm.prank(a);
        cf2.donate{value: 100}();
        vm.roll(11);
        cf2.withdraw();
        assertEq(address(g).balance, 100);
    }

    // an owner contract whose receive() writes storage can never get the
    // funds (transfer forwards only 2300 gas), and donors cannot reclaim
    // since the goal was reached: the funds are stuck
    function test_owner_contract_stuck() public {
        BadOwner bo = new BadOwner();
        Crowdfund cf2 = new Crowdfund(payable(address(bo)), 10, 100);
        vm.prank(a);
        cf2.donate{value: 100}();
        vm.roll(11);
        vm.expectRevert();
        cf2.withdraw();
        vm.prank(a);
        vm.expectRevert();
        cf2.reclaim();
        assertEq(address(cf2).balance, 100);
    }
}
