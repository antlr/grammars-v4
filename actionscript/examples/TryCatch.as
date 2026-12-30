package
{
    public class TryCatchExample
    {
        public function safeDivide(a:Number, b:Number):Number
        {
            var result:Number = 0;

            try
            {
                if (b == 0)
                {
                    throw new Error("division by zero");
                }
                result = a / b;
            }
            catch (e:Error)
            {
                trace("caught: " + e.message);
                result = NaN;
            }
            finally
            {
                trace("safeDivide complete");
            }

            return result;
        }
    }
}
