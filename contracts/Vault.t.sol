// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import {Vault} from "./Vault.sol";

contract VaultTest is Test {
    Vault vault;
    address a = makeAddr("a");   // owner
    address b = makeAddr("b");   // recovery
    address z = makeAddr("z");   // receiver

    function setUp() public {
        vm.deal(a, 100);
        vm.prank(a);
        vault = new Vault(payable(b), 1000);
    }

    function test_cancel() public {
        vm.prank(a);
        payable(address(vault)).transfer(50);

        vm.prank(a);
        vault.withdraw(z, 20);
        assertEq(a.balance, 50);
        assertEq(address(vault).balance, 50);
        assertEq(z.balance, 0);

        // too early
        vm.prank(a);
        vm.expectRevert();
        vault.finalize();

        vm.roll(1001);
        vm.prank(b);
        vault.cancel();

        // nothing to finalize after cancel
        vm.prank(a);
        vm.expectRevert();
        vault.finalize();

        assertEq(address(vault).balance, 50);
    }

    function test_finalize() public {
        vm.prank(a);
        payable(address(vault)).transfer(50);

        vm.prank(a);
        vault.withdraw(z, 20);

        vm.roll(1001);
        vm.prank(a);
        vault.finalize();
        assertEq(address(vault).balance, 30);
        assertEq(z.balance, 20);
    }

    function test_recovery_cannot_be_owner() public {
        vm.prank(a);
        vm.expectRevert();
        new Vault(payable(a), 1000);
    }
}
