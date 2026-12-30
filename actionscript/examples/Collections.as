package
{
    public class Collections
    {
        public function buildConfig():Object
        {
            var numbers:Array = [1, 2, 3, 4, 5];
            var names:Vector.<String> = new Vector.<String>();
            names.push("alpha");
            names.push("beta");

            var config:Object = {
                enabled: true,
                maxRetries: 3,
                label: "config"
            };

            return config;
        }
    }
}
