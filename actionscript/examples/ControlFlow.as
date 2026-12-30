package
{
    public class ControlFlow
    {
        public function run(n:int):String
        {
            var result:String = "";

            if (n < 0)
            {
                result = "negative";
            }
            else if (n == 0)
            {
                result = "zero";
            }
            else
            {
                result = "positive";
            }

            for (var i:int = 0; i < n; i++)
            {
                result += i.toString();
            }

            var j:int = 0;
            while (j < n)
            {
                j++;
            }

            do
            {
                j--;
            }
            while (j > 0);

            switch (n)
            {
                case 0:
                    result += "-switch-zero";
                    break;
                case 1:
                    result += "-switch-one";
                    break;
                default:
                    result += "-switch-other";
                    break;
            }

            return result;
        }
    }
}
