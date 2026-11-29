// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

import {Test} from "forge-std/Test.sol";
import "./LowLevelCall.sol";

contract LowLevelCallTest is Test {
    Caller c;
    Target t;
    address e = makeAddr("e");

    function setUp() public {
        c = new Caller{value: 100}();
        t = new Target();
    }

    function test_issue_example() public {
        PayableTarget p = new PayableTarget();
        c.foo(address(p));
        assertEq(p.x(), 51);
        c.fie{value: 2}(address(p));
        assertEq(p.x(), 52);
        assertEq(address(p).balance, 2);
    }

    // with a non-payable fallback, the call with value fails, and fie reverts
    function test_issue_example_nonpayable_fallback() public {
        c.foo(address(t));
        assertEq(t.x(), 51);
        vm.expectRevert();
        c.fie{value: 2}(address(t));
        assertEq(t.x(), 51);
    }

    function test_call_function() public {
        c.callF(address(t), 0, 7);
        assertTrue(c.succ());
        assertEq(t.x(), 7);
        c.callG(address(t), 42, true);
        assertTrue(c.succ());
        assertEq(t.x(), 42);
        c.callG(address(t), 5, false);
        assertTrue(c.succ());
        assertEq(t.x(), 42);
    }

    function test_selector_mismatch() public {
        c.callFUint(address(t));
        assertTrue(c.succ());
        assertEq(t.x(), 1);       // fallback, not f(51)
    }

    function test_missing_arguments() public {
        c.callFNoArgs(address(t));
        assertFalse(c.succ());
        assertEq(t.x(), 0);
    }

    // a failed call rolls back the callee, but not the caller
    function test_failure_rollback() public {
        c.callFail(address(t));
        assertFalse(c.succ());
        assertEq(t.x(), 0);
        assertEq(c.y(), 1);
    }

    function test_value() public {
        c.callDeposit(address(t), 10);
        assertTrue(c.succ());
        assertEq(t.x(), 10);
        assertEq(address(t).balance, 10);
        assertEq(address(c).balance, 90);
    }

    // sending ETH to a non-payable function fails, and the ETH stays with the caller
    function test_value_nonpayable() public {
        c.callF(address(t), 5, 7);
        assertFalse(c.succ());
        assertEq(t.x(), 0);
        assertEq(address(t).balance, 0);
        assertEq(address(c).balance, 100);
        assertEq(c.y(), 1);
    }

    function test_insufficient_balance() public {
        c.callDeposit(address(t), 1000);
        assertFalse(c.succ());
        assertEq(address(c).balance, 100);
    }

    function test_internal_function() public {
        c.callH(address(t));
        assertTrue(c.succ());
        assertEq(t.x(), 1);       // fallback, not h
    }

    function test_getter() public {
        c.callGetter(address(t));
        assertTrue(c.succ());
        assertEq(t.x(), 0);
    }

    function test_unknown_function() public {
        c.callUnknown(address(t), 0);
        assertTrue(c.succ());
        assertEq(t.x(), 1);
        // the fallback of Target is not payable
        c.callUnknown(address(t), 1);
        assertFalse(c.succ());
        assertEq(t.x(), 1);

        PayableTarget p = new PayableTarget();
        c.callUnknown(address(p), 3);
        assertTrue(c.succ());
        assertEq(p.x(), 1);
        assertEq(address(p).balance, 3);
    }

    // with empty calldata, receive() is preferred to fallback()
    function test_receive_vs_fallback() public {
        ReceiveTarget r = new ReceiveTarget();
        c.callEmpty(address(r), 1);
        assertTrue(c.succ());
        c.callUnknown(address(r), 1);
        assertTrue(c.succ());
        assertEq(r.r(), 1);
        assertEq(r.fb(), 1);
        assertEq(address(r).balance, 2);
    }

    // without receive(), the fallback() is executed also on empty calldata
    function test_empty_calldata_fallback() public {
        c.callEmpty(address(t), 0);
        assertTrue(c.succ());
        assertEq(t.x(), 1);
        c.callEmpty(address(t), 1);
        assertFalse(c.succ());
    }

    // without receive() and fallback(), unmatched calls fail
    function test_no_fallback() public {
        NoFallback n = new NoFallback();
        c.callUnknown(address(n), 0);
        assertFalse(c.succ());
        c.callEmpty(address(n), 0);
        assertFalse(c.succ());
        c.callF(address(n), 0, 3);
        assertTrue(c.succ());
        assertEq(n.x(), 3);
    }

    // calls to accounts without code always succeed
    function test_call_eoa() public {
        c.callEmpty(e, 4);
        assertTrue(c.succ());
        c.callF(e, 1, 7);
        assertTrue(c.succ());
        assertEq(e.balance, 5);
    }

    // low-level calls forward all the gas: unlike transfer, the callee can write the storage
    function test_storage_write_in_receive() public {
        ReceiveTarget r = new ReceiveTarget();
        c.callEmpty(address(r), 0);
        assertTrue(c.succ());
        assertEq(r.r(), 1);
    }

    function test_high_level_call_to_fallback() public {
        c.callZzz(address(t));
        assertEq(t.x(), 1);
    }
}
