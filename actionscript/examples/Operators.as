package
{
    public class Operators
    {
        public function evaluate(a:int, b:int, obj:Object):Boolean
        {
            var sum:int = a + b * 2 - (a % b);
            var shifted:int = (a << 2) >> 1;
            var mask:int = (a & b) | (~b ^ 1);
            var flag:Boolean = (a > b) && (b >= 0) || !(a == b);
            var ternary:String = flag ? "yes" : "no";
            var isObj:Boolean = obj is Object;
            var asNum:Number = obj as Number;
            var strict:Boolean = (a === b) && (a !== 0);

            sum += 1;
            sum -= 1;
            sum *= 2;
            sum /= 2;

            return flag && isObj && strict && (asNum != 0) && (mask != 0) && (shifted != 0) && (ternary != null);
        }
    }
}
