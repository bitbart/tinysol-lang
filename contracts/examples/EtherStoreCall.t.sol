// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import "./EtherStoreCall.sol";

contract EtherStoreCallTest is Test {
    address a = makeAddr("a");   // honest user
    address m = makeAddr("m");   // adversary

    function setUp() public {
        vm.deal(a, 10);
        vm.deal(m, 1);
    }

    function test_deposit_withdraw() public {
        EtherStoreCall store = new EtherStoreCall();
        vm.prank(a);
        store.deposit{value: 10}();
        assertEq(store.balances(a), 10);
        vm.prank(a);
        store.withdraw();
        assertEq(a.balance, 10);
        assertEq(store.balances(a), 0);
        vm.prank(a);
        vm.expectRevert();
        store.withdraw();
    }

    // the attacker drains the store, re-entering withdraw 10 times
    function test_reentrancy() public {
        EtherStoreCall store = new EtherStoreCall();
        vm.prank(a);
        store.deposit{value: 10}();

        vm.prank(m);
        EtherStoreCallAttack attacker = new EtherStoreCallAttack(address(store));
        vm.prank(m);
        attacker.attack{value: 1}();

        assertEq(address(store).balance, 0);
        assertEq(address(attacker).balance, 11);
        assertEq(attacker.reentered(), 10);
        // the honest user cannot withdraw anymore
        vm.prank(a);
        vm.expectRevert();
        store.withdraw();
    }

    // in the fixed version, the reentrant withdraw fails, and so does the attack
    function test_reentrancy_fixed() public {
        EtherStoreCallFixed store = new EtherStoreCallFixed();
        vm.prank(a);
        store.deposit{value: 10}();

        vm.prank(m);
        EtherStoreCallFixedAttack attacker = new EtherStoreCallFixedAttack(address(store));
        vm.prank(m);
        vm.expectRevert();
        attacker.attack{value: 1}();

        assertEq(address(store).balance, 10);
        vm.prank(a);
        store.withdraw();
        assertEq(a.balance, 10);
    }
}
