pragma solidity ^0.8.0;

contract VisibilityMutability {
    uint256 public pubVar;
    uint256 private privVar;
    uint256 internal intVar;

    function pureFn(uint256 a, uint256 b) public pure returns (uint256) {
        return a + b;
    }

    function viewFn() public view returns (uint256) {
        return pubVar;
    }

    function payableFn() external payable {
        pubVar = msg.value;
    }

    function privateHelper() private {
        privVar = 1;
    }

    function internalHelper() internal {
        intVar = 2;
    }
}
