// Connection from the HoloLens app to the study server (StudyServer/server.py).
// Finds the server by itself on the local network (the server broadcasts "ARSTRESS_SERVER <port>" on UDP 8766),
// or uses serverUrl if one is set (e.g. a fixed address or an https tunnel: wss://example.ts.net/ws?role=hololens).
// Receives the page's messages (board type, guidance on/off) and sends HoloLens events back. Reconnects on its own.
// Needs the InternetClient, InternetClientServer and PrivateNetworkClientServer capabilities on HoloLens (UWP).

using System;
using System.Collections.Concurrent;
using System.Net;
using System.Net.Sockets;
using System.Net.WebSockets;
using System.Text;
using System.Threading;
using System.Threading.Tasks;
using UnityEngine;

namespace ARStress.BoardInspection
{
    public class StudyLink : MonoBehaviour
    {
        [Tooltip("Leave empty to find the server automatically on the local network. Otherwise e.g. ws://192.168.0.10:8080/ws?role=hololens")]
        public string serverUrl = "";
        public int discoveryPort = 8766;

        public event Action<string> MessageReceived;   // raised on the main thread
        public bool Connected => socket != null && socket.State == WebSocketState.Open;
        public string CurrentUrl { get; private set; } = "";

        ClientWebSocket socket;
        CancellationTokenSource cts;
        readonly ConcurrentQueue<string> inbox = new ConcurrentQueue<string>();
        readonly ConcurrentQueue<string> outbox = new ConcurrentQueue<string>();
        volatile string discoveredUrl;

        void OnEnable()
        {
            cts = new CancellationTokenSource();
            if (string.IsNullOrWhiteSpace(serverUrl)) Task.Run(() => DiscoveryLoop(cts.Token));
            Task.Run(() => ConnectLoop(cts.Token));
        }

        void OnDisable()
        {
            cts?.Cancel();
            try { socket?.Abort(); } catch { }
        }

        void Update()
        {
            while (inbox.TryDequeue(out var msg)) MessageReceived?.Invoke(msg);
        }

        public void Send(string json)
        {
            outbox.Enqueue(json);
            while (outbox.Count > 200) outbox.TryDequeue(out _);   // don't grow without limit while offline
        }

        async Task DiscoveryLoop(CancellationToken ct)
        {
            UdpClient udp = null;
            try
            {
                udp = new UdpClient();
                udp.Client.SetSocketOption(SocketOptionLevel.Socket, SocketOptionName.ReuseAddress, true);
                udp.Client.Bind(new IPEndPoint(IPAddress.Any, discoveryPort));
                udp.EnableBroadcast = true;
                while (!ct.IsCancellationRequested)
                {
                    var res = await udp.ReceiveAsync();
                    var text = Encoding.ASCII.GetString(res.Buffer);
                    if (!text.StartsWith("ARSTRESS_SERVER ")) continue;
                    var port = text.Substring(16).Trim();
                    var url = $"ws://{res.RemoteEndPoint.Address}:{port}/ws?role=hololens";
                    if (url != discoveredUrl) { discoveredUrl = url; Debug.Log("[StudyLink] Found server " + url); }
                }
            }
            catch (Exception e) { if (!ct.IsCancellationRequested) Debug.LogWarning("[StudyLink] Discovery stopped: " + e.Message); }
            finally { udp?.Close(); }
        }

        async Task ConnectLoop(CancellationToken ct)
        {
            while (!ct.IsCancellationRequested)
            {
                string url = string.IsNullOrWhiteSpace(serverUrl) ? discoveredUrl : serverUrl.Trim();
                if (string.IsNullOrEmpty(url)) { await Task.Delay(1000); continue; }
                socket = new ClientWebSocket();
                socket.Options.KeepAliveInterval = TimeSpan.FromSeconds(15);
                try
                {
                    await socket.ConnectAsync(new Uri(url), ct);
                    CurrentUrl = url;
                    Debug.Log("[StudyLink] Connected to " + url);
                    var recv = ReceiveLoop(socket, ct);
                    while (socket.State == WebSocketState.Open && !ct.IsCancellationRequested)
                    {
                        while (outbox.TryDequeue(out var msg))
                        {
                            var bytes = Encoding.UTF8.GetBytes(msg);
                            await socket.SendAsync(new ArraySegment<byte>(bytes), WebSocketMessageType.Text, true, ct);
                        }
                        if (recv.IsCompleted) break;
                        await Task.Delay(30);
                    }
                }
                catch (Exception e) { if (!ct.IsCancellationRequested) Debug.Log("[StudyLink] Not connected (" + e.Message + "), retrying"); }
                finally
                {
                    try { socket.Abort(); } catch { }
                    CurrentUrl = "";
                }
                await Task.Delay(2000);
            }
        }

        async Task ReceiveLoop(ClientWebSocket ws, CancellationToken ct)
        {
            var buffer = new byte[16384];
            var sb = new StringBuilder();
            while (ws.State == WebSocketState.Open && !ct.IsCancellationRequested)
            {
                var result = await ws.ReceiveAsync(new ArraySegment<byte>(buffer), ct);
                if (result.MessageType == WebSocketMessageType.Close) break;
                sb.Append(Encoding.UTF8.GetString(buffer, 0, result.Count));
                if (result.EndOfMessage) { inbox.Enqueue(sb.ToString()); sb.Clear(); }
            }
        }
    }
}
