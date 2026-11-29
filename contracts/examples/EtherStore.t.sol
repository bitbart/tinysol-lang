// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import {EtherStore, EtherStoreAttack} from "./EtherStore.sol";

contract EtherStoreTest is Test {
    EtherStore store;
    address a = makeAddr("a");
    address m = makeAddr("m");   // adversary

    function setUp() public {
        vm.deal(a, 100);
        vm.deal(m, 1);
        vm.prank(a);
        store = new EtherStore();
        vm.prank(a);
        store.deposit{value: 100}();
    }

    function test_deposit_withdraw() public {
        assertEq(a.balance, 0);
        assertEq(address(store).balance, 100);

        vm.prank(m);
        store.deposit{value: 1}();
        assertEq(store.balances(m), 1);
        assertEq(m.balance, 0);
        assertEq(address(store).balance, 101);

        vm.prank(m);
        store.withdraw();
        assertEq(store.balances(m), 0);
        assertEq(m.balance, 1);
        assertEq(address(store).balance, 100);

        // nothing left to withdraw
        vm.prank(m);
        vm.expectRevert();
        store.withdraw();
    }

    // transfer() triggers the receive() of the attacker, but forwards only
    // 2300 gas: the reentrant withdraw() fails, and so does the whole attack.
    function test_reentrancy_fails() public {
        vm.prank(m);
        EtherStoreAttack attacker = new EtherStoreAttack(address(store));

        vm.prank(m);
        vm.expectRevert();
        attacker.attack{value: 1}();

        assertEq(address(store).balance, 100);
        assertEq(m.balance, 1);
    }
}
