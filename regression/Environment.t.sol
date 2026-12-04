// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import {Env, Reverter} from "./Environment.sol";

contract EnvironmentTest is Test {
    Env e1;
    Env e2;
    address a = makeAddr("a");
    address b = makeAddr("b");

    function setUp() public {
        vm.deal(a, 100);
        e1 = new Env();
        e2 = new Env();
        e1.setOther(address(e2));
    }

    function test_msg_sender_and_value() public {
        vm.prank(a);
        e1.record{value: 7}();
        assertEq(e1.sender(), a);
        assertEq(e1.amount(), 7);
        assertEq(a.balance, 93);
    }

    // the balance of the contract already includes msg.value
    function test_balance_during_call() public {
        vm.prank(a);
        e1.record{value: 7}();
        assertEq(e1.balanceDuring(), 7);
        vm.prank(a);
        e1.record{value: 3}();
        assertEq(e1.balanceDuring(), 10);
    }

    // in a nested call, msg.sender is the calling contract
    function test_nested_call() public {
        vm.prank(a);
        e1.forward{value: 10}(4);
        assertEq(e2.sender(), address(e1));
        assertEq(e2.amount(), 4);
        assertEq(e2.balanceDuring(), 4);
        assertEq(address(e1).balance, 6);
        assertEq(e1.balanceOf(address(e2)), 4);
    }

    // the caller cannot forward more than its balance
    function test_nested_call_insufficient_balance() public {
        vm.prank(a);
        vm.expectRevert();
        e1.forward{value: 3}(4);
        assertEq(a.balance, 100);
    }

    function test_block_number() public {
        vm.roll(42);
        e1.record();
        assertEq(e1.blockNum(), 42);
        vm.roll(50);
        e1.record();
        assertEq(e1.blockNum(), 50);
    }

    function test_transfer() public {
        vm.prank(a);
        e1.record{value: 10}();
        e1.pay(payable(b), 3);
        assertEq(b.balance, 3);
        // transfer of 0 wei
        e1.pay(payable(b), 0);
        assertEq(b.balance, 3);
        // more than the balance
        vm.expectRevert();
        e1.pay(payable(b), 8);
        assertEq(e1.balanceOf(address(e1)), 7);
    }

    function test_revert_undoes_nested_effects() public {
        vm.prank(a);
        Reverter r = new Reverter{value: 10}(address(e1));
        vm.expectRevert();
        r.f(true);
        assertEq(r.x(), 0);
        assertEq(e1.amount(), 0);
        assertEq(address(e1).balance, 0);
        assertEq(address(r).balance, 10);

        r.f(false);
        assertEq(r.x(), 1);
        assertEq(e1.sender(), address(r));
        assertEq(address(e1).balance, 1);
    }
}
