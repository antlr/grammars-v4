pragma solidity ^0.8.0;

contract ControlFlow {
    function classify(int256 a) public pure returns (uint256) {
        if (a < 0) {
            return 0;
        } else if (a == 0) {
            return 1;
        } else {
            return 2;
        }
    }

    function sumUpTo(uint256 n) public pure returns (uint256) {
        uint256 total = 0;
        for (uint256 i = 0; i < n; i++) {
            if (i % 2 == 0) {
                continue;
            }
            total += i;
        }
        return total;
    }

    function countDown(uint256 n) public pure returns (uint256) {
        uint256 count = 0;
        while (n > 0) {
            n--;
            count++;
            if (count > 100) {
                break;
            }
        }
        return count;
    }
}
