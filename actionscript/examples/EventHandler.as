package com.example.events
{
    import flash.display.Sprite;
    import flash.events.MouseEvent;

    public dynamic class Button extends Sprite
    {
        private var _label:String;

        public function Button(label:String)
        {
            _label = label;
            this.addEventListener(MouseEvent.CLICK, handleClick);
        }

        private function handleClick(event:MouseEvent):void
        {
            trace("clicked: " + _label);
            dispatchAction(function ():void
            {
                trace("action dispatched");
            });
        }

        private function dispatchAction(callback:Function):void
        {
            if (callback != null)
            {
                callback();
            }
        }
    }
}
