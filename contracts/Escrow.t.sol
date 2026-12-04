// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import {Escrow} from "./Escrow.sol";

// an arbiter that cannot receive ETH
contract NoReceive { }

contract EscrowTest is Test {
    Escrow e;
    address b = makeAddr("b");   // buyer
    address s = makeAddr("s");   // seller
    address a = makeAddr("a");   // arbiter
    address c = makeAddr("c");   // someone else

    // the buyer deposits 10 wei; the fee of the arbiter is 2 wei
    function setUp() public {
        vm.deal(b, 100);
        vm.prank(b);
        e = new Escrow{value: 10}(s, a, 2);
    }

    function test_constructor() public {
        assertEq(address(e).balance, 10);
        assertEq(b.balance, 90);

        // the fee must be less than the deposit
        vm.prank(b);
        vm.expectRevert();
        new Escrow{value: 2}(s, a, 2);

        // the seller and the arbiter must be nonzero
        vm.prank(b);
        vm.expectRevert();
        new Escrow{value: 10}(address(0), a, 2);
        vm.prank(b);
        vm.expectRevert();
        new Escrow{value: 10}(s, address(0), 2);
    }

    function test_approve_payment() public {
        // only the buyer can approve the payment
        vm.prank(s);
        vm.expectRevert();
        e.approve_payment();

        vm.prank(b);
        e.approve_payment();

        // the payment cannot be approved twice
        vm.prank(b);
        vm.expectRevert();
        e.approve_payment();

        // anyone can redeem: the deposit goes to the seller
        vm.prank(c);
        e.redeem();
        assertEq(s.balance, 10);
        assertEq(address(e).balance, 0);

        // redeem only once
        vm.expectRevert();
        e.redeem();
    }

    function test_refund() public {
        // only the seller can refund
        vm.prank(b);
        vm.expectRevert();
        e.refund();

        vm.prank(s);
        e.refund();
        e.redeem();
        assertEq(b.balance, 100);
        assertEq(s.balance, 0);
    }

    function test_redeem_too_early() public {
        vm.expectRevert();
        e.redeem();
    }

    function test_arbitrate_buyer() public {
        // only the buyer or the seller can open a dispute
        vm.prank(c);
        vm.expectRevert();
        e.open_dispute();

        vm.prank(s);
        e.open_dispute();

        // no more approvals or refunds during a dispute, nor redeems
        vm.prank(b);
        vm.expectRevert();
        e.approve_payment();
        vm.prank(s);
        vm.expectRevert();
        e.refund();
        vm.expectRevert();
        e.redeem();

        // only the arbiter can arbitrate
        vm.prank(b);
        vm.expectRevert();
        e.arbitrate(b);

        // the recipient must be the buyer or the seller
        vm.prank(a);
        vm.expectRevert();
        e.arbitrate(c);

        vm.prank(a);
        e.arbitrate(b);
        assertEq(a.balance, 2);
        assertEq(address(e).balance, 8);

        e.redeem();
        assertEq(b.balance, 98);
        assertEq(address(e).balance, 0);
    }

    function test_arbitrate_seller() public {
        vm.prank(b);
        e.open_dispute();
        vm.prank(a);
        e.arbitrate(s);

        // cannot arbitrate twice
        vm.prank(a);
        vm.expectRevert();
        e.arbitrate(b);

        e.redeem();
        assertEq(s.balance, 8);
        assertEq(a.balance, 2);
    }

    // if the arbiter cannot receive the fee, arbitrate reverts (and the dispute stays open)
    function test_arbitrate_fee_rejected() public {
        NoReceive nr = new NoReceive();
        vm.prank(b);
        Escrow e2 = new Escrow{value: 10}(s, address(nr), 2);
        vm.prank(b);
        e2.open_dispute();
        vm.prank(address(nr));
        vm.expectRevert();
        e2.arbitrate(s);
        assertEq(address(e2).balance, 10);
    }
}
