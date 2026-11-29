// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import {PriceBet, Oracle} from "./PriceBet.sol";

contract PriceBetTest is Test {
    Oracle oracle;
    PriceBet bet;
    address a = makeAddr("a");   // owner
    address b = makeAddr("b");   // player

    function setUp() public {
        vm.deal(a, 100);
        vm.deal(b, 100);
        vm.prank(a);
        oracle = new Oracle(3);
        vm.prank(a);
        bet = new PriceBet{value: 100}(address(oracle), 1000, 5);
    }

    function test_win() public {
        assertEq(address(bet).balance, 100);

        vm.prank(b);
        bet.join{value: 100}();
        assertEq(address(bet).balance, 200);

        vm.roll(999);

        // exchange rate too low
        vm.prank(b);
        vm.expectRevert();
        bet.win();

        vm.prank(a);
        oracle.set_exchange_rate(8);

        vm.prank(b);
        bet.win();
        assertEq(address(bet).balance, 0);
        assertEq(b.balance, 200);
    }

    function test_timeout() public {
        vm.prank(b);
        bet.join{value: 100}();

        vm.expectRevert();
        bet.timeout();

        vm.roll(1001);
        bet.timeout();
        assertEq(a.balance, 200);
    }

    function test_join_wrong_amount() public {
        vm.prank(b);
        vm.expectRevert();
        bet.join{value: 99}();
    }
}
