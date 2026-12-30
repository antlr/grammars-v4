package com.example.net
{
    public final class HttpStatus
    {
        public static const OK:int = 200;
        public static const NOT_FOUND:int = 404;
        public static const SERVER_ERROR:int = 500;

        internal function HttpStatus()
        {
        }

        public static function isSuccess(code:int):Boolean
        {
            return code >= 200 && code < 300;
        }
    }
}
