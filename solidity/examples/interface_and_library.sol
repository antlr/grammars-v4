pragma solidity ^0.8.0;

interface IToken {
    function totalSupply() external view returns (uint256);
    function transfer(address to, uint256 value) external returns (bool);
}

library SafeMath {
    function add(uint256 a, uint256 b) internal pure returns (uint256) {
        uint256 c = a + b;
        require(c >= a);
        return c;
    }
}

contract Token is IToken {
    using SafeMath for uint256;

    uint256 supply;

    function totalSupply() external view returns (uint256) {
        return supply;
    }

    function transfer(address to, uint256 value) external returns (bool) {
        supply = supply.add(value);
        return true;
    }
}
