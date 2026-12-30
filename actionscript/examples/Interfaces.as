package com.example.io
{
    public interface ISerializable
    {
        function serialize():String;
        function deserialize(data:String):void;
    }

    public interface INamed extends ISerializable
    {
        function getName():String;
    }

    public class Record implements INamed
    {
        private var _name:String;

        public function Record(name:String)
        {
            _name = name;
        }

        public function getName():String
        {
            return _name;
        }

        public function serialize():String
        {
            return _name;
        }

        public function deserialize(data:String):void
        {
            _name = data;
        }
    }
}
