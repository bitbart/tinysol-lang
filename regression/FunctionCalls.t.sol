// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import {Counter, CounterCaller, NestedReturn, NestedReturnCaller, Shadow, ShadowCaller,
        CallbackA, CallbackB, Factorial, FactorialCaller, PingPongC, PingPongD,
        Payee, Payer, IntPayee, IntPayer, Receiver, Bouncer, Sender} from "./FunctionCalls.sol";

contract FunctionCallsTest is Test {
    address a = makeAddr("a");

    function setUp() public {
        vm.deal(a, 1000);
    }

    function test_call() public {
        vm.prank(a);
        Counter c = new Counter{value: 1}();
        CounterCaller d = new CounterCaller(address(c));
        assertEq(c.x(), 1);
        d.g();
        assertEq(c.x(), 2);
        assertEq(c.y(), -2);
    }

    function test_nested_return() public {
        NestedReturn c = new NestedReturn();
        NestedReturnCaller d = new NestedReturnCaller(address(c));
        d.g();
        assertEq(d.x(), 2);
    }

    function test_caller_locals() public {
        Shadow c = new Shadow();
        ShadowCaller d = new ShadowCaller(address(c));
        d.g();
        assertEq(c.x(), 7);
        assertEq(d.y(), 1);
    }

    function test_callback() public {
        CallbackA ca = new CallbackA();
        CallbackB cb = new CallbackB(address(ca));
        ca.setB(address(cb));
        cb.g();
        assertEq(ca.x(), 7);
        assertEq(cb.y(), 1);
    }

    function test_recursion() public {
        Factorial c = new Factorial();
        FactorialCaller d = new FactorialCaller(address(c));
        d.g(5);
        assertEq(d.y(), 120);
        assertEq(c.fact(0), 1);
    }

    function test_mutual_recursion() public {
        PingPongC c = new PingPongC();
        vm.prank(a);
        PingPongD d = new PingPongD{value: 100}(address(c));
        c.setD(address(d));
        d.g();
        assertEq(address(c).balance, 100);
        assertEq(address(d).balance, 0);
    }

    function test_payable_call() public {
        Payee c = new Payee();
        vm.prank(a);
        Payer d = new Payer{value: 100}(address(c));
        d.dp(10);
        assertEq(c.x(), 10);
        assertEq(address(c).balance, 10);
        assertEq(address(d).balance, 90);

        // not enough balance
        vm.expectRevert();
        d.dp(91);
    }

    function test_payable_call_result() public {
        IntPayee c = new IntPayee();
        vm.prank(a);
        IntPayer d = new IntPayer{value: 100}(address(c));
        d.g();
        assertEq(c.y(), 2);
        assertEq(address(c).balance, 2);
        assertEq(d.x(), 4);
        assertEq(address(d).balance, 98);
    }

    function test_receive_transfer() public {
        Receiver c = new Receiver();
        vm.prank(a);
        Sender d = new Sender{value: 100}();
        vm.expectRevert();
        d.sendTransfer(address(c));
        assertEq(c.x(), 0);
        assertEq(address(c).balance, 0);
    }

    function test_receive_call() public {
        Receiver c = new Receiver();
        vm.prank(a);
        Sender d = new Sender{value: 100}();
        d.sendCall(address(c));
        assertEq(c.x(), 1);
        assertEq(address(c).balance, 1);
        assertEq(address(d).balance, 99);
    }

    function test_receive_callback_transfer() public {
        vm.prank(a);
        Sender d = new Sender{value: 100}();
        Bouncer c = new Bouncer(address(d));
        vm.expectRevert();
        d.sendTransfer(address(c));
        assertEq(d.x(), 0);
    }

    function test_receive_callback_call() public {
        vm.prank(a);
        Sender d = new Sender{value: 100}();
        Bouncer c = new Bouncer(address(d));
        d.sendCall(address(c));
        assertEq(d.x(), 1);
        assertEq(address(c).balance, 1);
        assertEq(address(d).balance, 99);
    }
}
