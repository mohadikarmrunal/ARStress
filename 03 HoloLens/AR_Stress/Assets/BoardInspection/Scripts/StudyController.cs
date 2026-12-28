// Ties the HoloLens app together:
// - every board on the lab page has a Vuforia VuMark strip standing upright on its LEFT
//   (database ARStress_VuMark, template PCB_Check; website: strips.js);
// - the marker's ID says the board type and whether guidance is on:  id = 2*type + guidance  (type A=0, B=1, P=2),
//   so the app decides by itself, without any network connection;
// - the board sits at a fixed place next to the marker, so the guidance (BoardOverlay) is placed there, at real size;
// - guidance shows only while the marker is actually seen (with a short hold), so it can't linger when the next board appears;
// - reports a simple state for the StatusDot, logs a camera check every 5 s, and sends events to StudyLink (if connected).
// Geometry must match strips.js: marker SVG 601 x 258.143 drawn 133.477 mm long (= board height), turned 90 deg
// anticlockwise (its +X points up the screen, its top points left); board 216 mm wide, its centre 142.76 mm to the
// right of the marker's centre. The VuMark origin is 1 / 2 SVG units off the marker's centre (see markerOriginOffset).

using System;
using System.Collections.Generic;
using UnityEngine;
using Vuforia;

namespace ARStress.BoardInspection
{
    public class StudyController : MonoBehaviour
    {
        [Header("VuMark database (StreamingAssets)")]
        public string databasePath = "Vuforia/ARStress_VuMark.xml";
        public string templateName = "PCB_Check";

        [Tooltip("Real width of the board on the monitor in metres (BOARD_MM in strips.js).")]
        public float boardWidth = 0.216f;
        [Tooltip("Board centre seen from the marker centre, along the marker's own axes (metres): x = marker right (= screen up), z = marker top (= screen left).")]
        public Vector2 boardFromMarker = new Vector2(0f, -0.14276f);
        [Tooltip("Marker centre seen from the VuMark origin (metres, marker x / z). Origin (299.457, 127.083) vs centre (300.5, 129.07) in SVG units of 0.222 mm.")]
        public Vector2 markerOriginOffset = new Vector2(0.000232f, -0.000442f);
        [Tooltip("Seconds the guidance stays after the marker was last seen directly (TRACKED). On HoloLens a marker in view switches between TRACKED and EXTENDED_TRACKED, so this bridges the gaps.")]
        public float holdSeconds = 1.5f;

        public StudyLink link;

        public enum AppState { Starting, Looking, Found, Error, NoCamera }
        /// <summary>What the app is doing, shown by the StatusDot.</summary>
        public AppState State { get; private set; } = AppState.Starting;

        static readonly string[] Types = { "A", "B", "P" };

        class Board
        {
            public string type;
            public BoardOverlay overlay;
            public bool shown;
            public float lastSeen = -10f;
            public float lastDirect = -10f;
        }

        readonly Dictionary<string, Board> boards = new Dictionary<string, Board>();
        VuMarkBehaviour template;
        bool created;
        string lastSeenKey = "";

        void Start()
        {
            if (link == null) link = GetComponent<StudyLink>();
            foreach (var t in Types) boards[t] = new Board { type = t, overlay = MakeOverlay(t) };
            VuforiaApplication.Instance.OnVuforiaInitialized += OnVuforiaInitialized;
            VuforiaApplication.Instance.OnVuforiaStarted += CreateVuMark;
            if (VuforiaApplication.Instance.IsRunning) CreateVuMark();
        }

        void OnDestroy()
        {
            if (VuforiaApplication.Instance != null)
            {
                VuforiaApplication.Instance.OnVuforiaInitialized -= OnVuforiaInitialized;
                VuforiaApplication.Instance.OnVuforiaStarted -= CreateVuMark;
            }
        }

        void OnVuforiaInitialized(VuforiaInitError error)
        {
            if (error != VuforiaInitError.NONE) { State = AppState.Error; Debug.LogError("[StudyController] Vuforia could not start: " + error); }
        }

        void CreateVuMark()
        {
            if (created) return;
            created = true;
            try
            {
                template = VuforiaBehaviour.Instance.ObserverFactory.CreateVuMarkBehaviour(databasePath, templateName);
                template.gameObject.name = "VuMark_Board";
                State = AppState.Looking;
                Debug.Log($"[StudyController] VuMark template {templateName} from {databasePath} ready, size {template.GetSize()}");
            }
            catch (Exception e)
            {
                State = AppState.Error;
                Debug.LogError($"[StudyController] Could not create the VuMark observer: {e}");
            }
        }

        BoardOverlay MakeOverlay(string type)
        {
            var go = new GameObject("Overlay_" + type);
            var ov = go.AddComponent<BoardOverlay>();
            ov.boardType = type;
            ov.boardWidth = boardWidth;
            ov.guidanceVisible = false;
            return ov;
        }

        void Update()
        {
            // On HoloLens Vuforia can be running before Start() subscribed: create the observer as soon as it runs.
            if (!created && State != AppState.Error && VuforiaApplication.Instance != null && VuforiaApplication.Instance.IsRunning) CreateVuMark();
            if (!created || State == AppState.Error) return;
            CameraCheck();

            bool anySeen = false;
            foreach (var vm in VuforiaBehaviour.Instance.World.GetObserverBehaviours<VuMarkBehaviour>())
            {
                if (vm == null || vm.InstanceId == null) continue;
                var st = vm.TargetStatus.Status;
                if (st != Status.TRACKED && st != Status.EXTENDED_TRACKED) continue;
                bool direct = st == Status.TRACKED;                             // seen in this camera frame
                int id = (int)vm.InstanceId.NumericValue;
                int typeIndex = id / 2;
                if (typeIndex < 0 || typeIndex >= Types.Length) { Debug.LogWarning("[StudyController] Unknown marker ID " + id); continue; }
                bool guidance = (id % 2) == 1;
                var b = boards[Types[typeIndex]];
                if (!direct && Time.time - b.lastDirect > holdSeconds) continue;   // only remembered for too long: ignore
                if (direct) b.lastDirect = Time.time;
                anySeen = true;

                // Board centre: fixed offset from the marker, in the marker's plane (unit axes, so the marker's scale doesn't matter).
                var t = vm.transform;
                Vector2 o = markerOriginOffset + boardFromMarker;
                Vector3 centre = t.position + t.right * o.x + t.forward * o.y + t.up * 0.001f;
                // Overlay: faces the viewer (forward = into the screen), its up = board top = marker +X (the marker stands turned).
                var rot = Quaternion.LookRotation(-t.up, t.right);
                var n = GuidanceNudge.Offset;                                    // voice fine-tuning, board axes
                centre += rot * new Vector3(n.x, n.y, n.z);
                b.overlay.transform.SetPositionAndRotation(centre, rot);
                b.overlay.transform.localScale = Vector3.one;

                if (guidance) { if (direct) b.lastSeen = Time.time; }
                else b.lastSeen = -10f;                                          // marker says "off": hide at once

                string key = Types[typeIndex] + (guidance ? "+" : "-");
                if (key != lastSeenKey) { lastSeenKey = key; SendEvent("marker_seen", Types[typeIndex], guidance); Debug.Log($"[StudyController] Marker ID {id}: board {Types[typeIndex]}, guidance {(guidance ? "on" : "off")}"); }
            }

            foreach (var b in boards.Values)
            {
                bool want = Time.time - b.lastSeen <= holdSeconds;
                if (want == b.shown) continue;
                b.shown = want;
                b.overlay.SetVisible(want);
                Debug.Log($"[Guidance] board {b.type} {(want ? "SHOWN" : "hidden")} at {b.overlay.transform.position:F3}, camera at {Camera.main?.transform.position:F3} looking {Camera.main?.transform.forward:F2}");
                SendEvent(want ? "guidance_shown" : "guidance_hidden", b.type, want);
            }
            if (!anySeen && lastSeenKey != "") lastSeenKey = "";
            State = anySeen ? AppState.Found : (cameraLive ? AppState.Looking : AppState.NoCamera);
        }

        // ---- camera check: is Vuforia getting live pictures? Logs every 5 s, drives the blue dot ----
        float nextCheck, nextLog, lastFrameChange = -100f;
        int lastSum = int.MinValue, frameChanges;
        bool formatTried, everImage, cameraLive = true;

        void CameraCheck()
        {
            if (Time.time < nextCheck) return;
            nextCheck = Time.time + 0.5f;
            var cd = VuforiaBehaviour.Instance.CameraDevice;
            string img = "none";
            try
            {
                if (!formatTried) { formatTried = true; Debug.Log("[Camera] SetFrameFormat(GRAYSCALE) = " + cd.SetFrameFormat(PixelFormat.GRAYSCALE, true)); }
                var im = cd.GetCameraImage(PixelFormat.GRAYSCALE);
                if (im != null && im.Pixels != null && im.Pixels.Length > 0)
                {
                    everImage = true;
                    var px = im.Pixels; int s = 17, step = Math.Max(1, px.Length / 997);
                    for (int i = 0; i < px.Length; i += step) s = unchecked(s * 31 + px[i]);
                    if (s != lastSum) { lastSum = s; lastFrameChange = Time.time; frameChanges++; }
                    img = im.Width + "x" + im.Height;
                }
            }
            catch (Exception e) { img = "error: " + e.Message; }
            // blue only when we know the camera is not delivering; without image access we can't tell, so stay amber
            cameraLive = !cd.IsActive ? false : (!everImage || Time.time - lastFrameChange < 3f);
            if (Time.time < nextLog) return;
            nextLog = Time.time + 5f;
            var vm = cd.GetVideoMode();
            var obs = new System.Text.StringBuilder();
            foreach (var ob in VuforiaBehaviour.Instance.World.GetObserverBehaviours<ObserverBehaviour>())
                obs.Append(ob.name + "=" + ob.TargetStatus.Status + "/" + ob.TargetStatus.StatusInfo + "  ");
            Debug.Log($"[Camera] active={cd.IsActive} mode={vm.width}x{vm.height}@{vm.frameRate:F0} image={img} newFrames5s={frameChanges} live={cameraLive} | observers: {obs}");
            frameChanges = 0;
        }

        void SendEvent(string ev, string board, bool guidance)
        {
            if (link == null) return;
            link.Send("{\"event\":\"" + ev + "\",\"board\":\"" + board + "\",\"guidance\":" + (guidance ? "true" : "false") +
                      ",\"hl_time\":\"" + DateTime.Now.ToString("HH:mm:ss.fff") + "\"}");
        }
    }
}
