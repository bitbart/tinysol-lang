//SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

// transfer() executes the receive() function of the recipient contract,
// forwarding only 2300 gas: enough for cheap operations, but not to write
// storage, or to read more than one (cold) storage slot.
// Tinysol does not count gas: it reverts on storage writes and on sending ETH,
// and allows everything else. Hence, TwoReads and ColdBalance are known
// divergences (see scripts/known_divergences.txt).

contract Sender {
    constructor() payable { }
    function go(address a) public { payable(a).transfer(1); }
}

contract Empty {
    receive() external payable { }
}

contract NoReceive {
    function f() public { }
}

contract Reverting {
    receive() external payable { require(false); }
}

// storage writes always fail
contract Counter {
    uint public x;
    receive() external payable { x += 1; }
}

// a storage write that is not executed costs nothing
contract CondWrite {
    uint x;
    receive() external payable { if (x == 1) x = 2; }
}

// one cold storage read (2100 gas) fits in the stipend
contract OneRead {
    uint x;
    receive() external payable { require(x == 0); }
}

// reading again the same slot is cheap (warm)
contract SameReadTwice {
    uint x;
    receive() external payable { require(x == 0); require(x == 0); }
}

contract MapRead {
    mapping (address => uint) m;
    receive() external payable { require(m[msg.sender] == 0); }
}

// two cold storage reads exceed the stipend
contract TwoReads {
    uint x;
    uint y;
    receive() external payable { require(x == 0 && y == 0); }
}

// constants are not stored in storage
contract Constant {
    uint constant MIN = 1;
    uint immutable max = 10;
    receive() external payable { require(msg.value >= MIN && msg.value <= max); }
}

// the balance of the contract itself and of the sender are cheap
contract Balances {
    receive() external payable {
        require(msg.value > 0);
        require(address(this).balance > 0);
        require(msg.sender.balance > 0);
    }
}

// the balance of an account not accessed before is expensive
contract ColdBalance {
    address a;
    constructor(address _a) { a = _a; }
    receive() external payable { require(a.balance == 0); }
}

// a call to the contract itself is cheap
contract SelfCall {
    receive() external payable { this.h(); }
    function h() external pure { }
}

// without receive(), transfer executes the fallback(), which must be payable
contract FallbackOnly {
    fallback() external payable { }
}

contract NonPayableFallback {
    fallback() external { }
}

contract FallbackWrites {
    uint x;
    fallback() external payable { x += 1; }
}

// receive() is preferred to fallback()
contract ReceiveAndFallback {
    uint x;
    receive() external payable { }
    fallback() external payable { x += 1; }
}
