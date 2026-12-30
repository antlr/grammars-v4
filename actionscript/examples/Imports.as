package com.example.util
{
    import flash.display.Sprite;
    import flash.events.Event;
    import flash.utils.*;

    public class ImportsExample extends Sprite
    {
        public function ImportsExample()
        {
            addEventListener(Event.ADDED_TO_STAGE, onAdded);
        }

        private function onAdded(event:Event):void
        {
            trace("added to stage");
        }
    }
}
