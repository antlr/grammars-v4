using System;
using System.Collections.Generic;

namespace Examples.Attributes
{
    [Serializable]
    [Obsolete("use Widget2 instead", false)]
    public class Widget
    {
        [field: NonSerialized]
        public string Name { get; set; } = "default";

        public int Quantity { get; set; } = 1;
    }

    public static class WidgetExtensions
    {
        public static bool IsAvailable(this Widget widget)
        {
            return widget != null && widget.Quantity > 0;
        }

        public static IEnumerable<Widget> WhereAvailable(this IEnumerable<Widget> widgets)
        {
            foreach (var w in widgets)
            {
                if (w.IsAvailable())
                {
                    yield return w;
                }
            }
        }
    }

    [AttributeUsage(AttributeTargets.Method)]
    public class AuditAttribute : Attribute
    {
        public string Reason { get; }

        public AuditAttribute(string reason)
        {
            Reason = reason;
        }
    }

    public class InventoryService
    {
        [Audit("periodic check")]
        public int CountAvailable(List<Widget> widgets)
        {
            int count = 0;
            foreach (var widget in widgets.WhereAvailable())
            {
                count++;
            }
            return count;
        }
    }
}
