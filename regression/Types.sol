// SPDX-License-Identifier: UNLICENSED
pragma solidity >= 0.8.2;

// Values of all types: default values, mappings with all key/value types,
// public getters, enums.
contract Types {
    enum State { IDLE, RUNNING, DONE }

    // state variables of all types, with their default values
    int public i;
    uint public u;
    bool public b;
    address public a;
    address payable public ap;
    State public s;
    Types public t;

    // mappings with all key and value types
    mapping (uint => bool) public ub;
    mapping (int => int) public ii;
    mapping (bool => address) public ba;
    mapping (address => uint) public au;

    // the values of all types
    function set(int i_, uint u_, bool b_, address a_) public {
        i = i_;
        u = u_;
        b = b_;
        a = a_;
        ap = payable(a_);
        t = this;
    }

    function setMaps(int k, address x) public {
        ub[uint(k * k)] = true;
        ii[k] = -k;
        ba[k > 0] = x;
        au[x] += 1;
    }

    // default values of local variables
    function localDefaults() public pure returns (bool) {
        int li; uint lu; bool lb; address la; State ls;
        return li == 0 && lu == 0 && !lb && la == address(0) && ls == State.IDLE;
    }

    // enums
    function start() public { require(s == State.IDLE); s = State.RUNNING; }
    function stop() public { require(s == State.RUNNING); s = State.DONE; }
    function setState(uint n) public { s = State(n); }
    function stateAsUint() public view returns (uint) { return uint(s); }
    function isDone() public view returns (bool) { return s == State.DONE; }
    function after_(uint n) public view returns (bool) { return uint(s) > n; }
}
