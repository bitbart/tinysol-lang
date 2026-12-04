//SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

// Low-level calls a.call{value: v}(data), with data = abi.encodeWithSignature(sig, args)
// or data = "", and the fallback() function.

contract Target {
    uint public x;

    fallback() external { x += 1; }

    function f(uint n) public { x += n; }

    function g(int a, bool b) public { if (b) x = uint(a); }

    // reverts after modifying the state: its effects are undone
    function fail() public { x = 100; require(false); }

    function deposit() public payable { x += msg.value; }

    // internal functions cannot be called from other contracts
    function h() internal { x = 999; }
}

contract PayableTarget {
    uint public x;
    fallback() external payable { x += 1; }
    function f(uint n) public { x += n; }
}

contract ReceiveTarget {
    uint public r;
    uint public fb;
    receive() external payable { r += 1; }
    fallback() external payable { fb += 1; }
}

contract NoFallback {
    uint public x;
    function f(uint n) public { x += n; }
}

// used to make a high-level call to a function that the target does not have
contract Iface {
    function zzz() public { }
}

contract Caller {
    bool public succ;
    uint public y;      // the state of the caller is not rolled back when a call fails

    constructor() payable { }

    // the example of the issue, with a payable fallback and the canonical signature f(uint256)
    function foo(address a) public {
        (bool ok, ) = a.call(abi.encodeWithSignature("f(uint256)", 51));
        require(ok);
    }

    function fie(address a) public payable {
        (bool ok, ) = a.call{value: 2}(abi.encodeWithSignature("f()"));
        require(ok);
    }

    function callF(address a, uint v, uint n) public {
        y += 1;
        (succ, ) = a.call{value: v}(abi.encodeWithSignature("f(uint256)", n));
    }

    // the selector is computed from the signature as written: f(uint) is not f(uint256)
    function callFUint(address a) public {
        (succ, ) = a.call(abi.encodeWithSignature("f(uint)", 51));
    }

    // missing arguments: decoding fails, and so does the call
    function callFNoArgs(address a) public {
        (succ, ) = a.call(abi.encodeWithSignature("f(uint256)"));
    }

    function callG(address a, int n, bool b) public {
        (succ, ) = a.call(abi.encodeWithSignature("g(int256,bool)", n, b));
    }

    function callFail(address a) public {
        y += 1;
        (succ, ) = a.call(abi.encodeWithSignature("fail()"));
    }

    function callDeposit(address a, uint v) public {
        (succ, ) = a.call{value: v}(abi.encodeWithSignature("deposit()"));
    }

    function callH(address a) public {
        (succ, ) = a.call(abi.encodeWithSignature("h()"));
    }

    // getters of public state variables are public functions
    function callGetter(address a) public {
        (succ, ) = a.call(abi.encodeWithSignature("x()"));
    }

    function callEmpty(address a, uint v) public {
        (succ, ) = a.call{value: v}("");
    }

    function callUnknown(address a, uint v) public {
        (succ, ) = a.call{value: v}(abi.encodeWithSignature("unknown()"));
    }

    // high-level call to a function that the target does not have: executes its fallback()
    function callZzz(address a) public {
        Iface(a).zzz();
    }
}
