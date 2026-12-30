package com.example.model
{
    public class Point
    {
        private static var count:int = 0;

        private var _x:Number;
        private var _y:Number;

        public function Point(x:Number, y:Number)
        {
            _x = x;
            _y = y;
            count++;
        }

        public function get x():Number
        {
            return _x;
        }

        public function set x(value:Number):void
        {
            _x = value;
        }

        public function get y():Number
        {
            return _y;
        }

        public function set y(value:Number):void
        {
            _y = value;
        }

        public static function getCount():int
        {
            return count;
        }
    }
}
