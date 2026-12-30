package
{
    public class ForEachExample
    {
        public function sumValues(values:Array):Number
        {
            var total:Number = 0;

            for each (var value:Number in values)
            {
                total += value;
            }

            for (var key:String in values)
            {
                trace(key);
            }

            return total;
        }
    }
}
