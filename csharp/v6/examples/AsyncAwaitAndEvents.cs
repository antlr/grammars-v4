using System;
using System.Threading.Tasks;

namespace Examples.AsyncEvents
{
    public delegate void NotifyHandler(object sender, EventArgs e);

    public class Downloader
    {
        public event NotifyHandler Completed;

        protected virtual void OnCompleted()
        {
            Completed?.Invoke(this, EventArgs.Empty);
        }

        public async Task<string> DownloadAsync(string url)
        {
            await Task.Delay(10);
            try
            {
                var result = await FetchAsync(url);
                OnCompleted();
                return result;
            }
            catch (InvalidOperationException ex)
            {
                throw new ApplicationException("download failed", ex);
            }
            finally
            {
                Console.WriteLine("done");
            }
        }

        private async Task<string> FetchAsync(string url)
        {
            await Task.Yield();
            return url?.ToUpper() ?? string.Empty;
        }
    }

    public class EventSubscriber
    {
        public async Task RunAsync()
        {
            var downloader = new Downloader();
            downloader.Completed += (sender, e) => Console.WriteLine("completed");
            var text = await downloader.DownloadAsync("http://example.com");
            Console.WriteLine(text);
        }
    }
}
