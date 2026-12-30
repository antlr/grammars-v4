package com.example.shapes
{
    public class Shape
    {
        protected var name:String;

        public function Shape(name:String)
        {
            this.name = name;
        }

        public function area():Number
        {
            return 0;
        }
    }

    public class Circle extends Shape
    {
        private var radius:Number;

        public function Circle(radius:Number)
        {
            super("circle");
            this.radius = radius;
        }

        public override function area():Number
        {
            return Math.PI * radius * radius;
        }
    }
}
