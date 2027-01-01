using System;
using System.Collections.Generic;

namespace Examples.Interpolation
{
    public class ConfigurationException : Exception
    {
        public ConfigurationException(string message) : base(message) { }
        public ConfigurationException(string message, Exception inner) : base(message, inner) { }
    }

    public class Configuration
    {
        private readonly Dictionary<string, string> values = new Dictionary<string, string>();

        public string this[string key]
        {
            get { return values.ContainsKey(key) ? values[key] : null; }
            set { values[key] = value; }
        }

        public int GetRequiredInt(string key)
        {
            var raw = this[key];
            if (raw == null)
            {
                throw new ConfigurationException($"missing required key '{key}'");
            }

            int result;
            if (!int.TryParse(raw, out result))
            {
                throw new ConfigurationException($"key '{key}' has invalid integer value: '{raw}'");
            }

            return result;
        }

        public override string ToString()
        {
            var name = values.ContainsKey("name") ? values["name"] : "unnamed";
            return $@"Configuration({name}, {values.Count} entries)";
        }
    }

    public class ConfigurationLoader
    {
        public Configuration Load(string[] lines)
        {
            var config = new Configuration();
            foreach (var line in lines)
            {
                var parts = line.Split('=');
                if (parts.Length != 2)
                {
                    continue;
                }

                try
                {
                    config[parts[0].Trim()] = parts[1].Trim();
                }
                catch (Exception ex) when (ex is FormatException)
                {
                    throw new ConfigurationException($"bad line: {line}", ex);
                }
            }
            return config;
        }
    }
}
