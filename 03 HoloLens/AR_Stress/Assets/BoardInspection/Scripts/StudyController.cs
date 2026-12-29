// Ties the HoloLens app together:
// - every board on the lab page has a Vuforia VuMark strip standing upright on its LEFT
//   (database ARStress_VuMark, template PCB_Check; website: strips.js);
// - the marker's ID says the board type and whether guidance is on:  id = 2*type + guidance  (type A=0, B=1, P=2),
//   so the app decides by itself, without any network connection;
// - the guidance is authored in the scene: BoardRig holds the marker and the board as reference images (hidden in the app)
//   and Guidance_A / _B / _P drawn on the board. The rig's origin and axes are the VuMark's (x = marker right = screen up,
//   y = towards the viewer, z = marker top = screen left), so moving the rig onto the marker puts the guidance on the board;
// - distance: Vuforia only knows the marker's assumed size, so the HoloLens depth sensor (SpatialDepth) gives the real
//   distance to the screen; the rig is scaled in x and z (the screen plane) by real/Vuforia distance, never in y,
//   so the guidance stays on the screen and grows with a bigger screen without getting thicker;
// - guidance shows only while the marker is actually seen (with a short hold), so it can't linger when the next board appears;
// - reports a simple state for the StatusDot, logs a camera check every 5 s, and sends events to StudyLink (if connected).
// Rig geometry matches strips.js: marker 133.477 mm long (= board height), turned 90 deg anticlockwise; board 216 mm wide,
// its centre 142.76 mm right of the marker centre (the VuMark origin is 0.2 / 0.4 mm off the marker centre).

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

        [Tooltip("Scene rig: origin and axes = VuMark origin and axes; children Guidance_A/B/P (BoardOverlay) and reference images.")]
        public Transform boardRig;
        [Tooltip("Use the HoloLens depth sensor for the real distance to the screen (falls back to Vuforia's distance).")]
        public bool useDepthSensor = true;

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
            if (boardRig == null) { var go = GameObject.Find("BoardRig"); if (go != null) boardRig = go.transform; }
            foreach (var ov in boardRig.GetComponentsInChildren<BoardOverlay>(true))
            {
                boards[ov.boardType] = new Board { type = ov.boardType, overlay = ov };
                ov.gameObject.SetActive(true);                                  // B and P may be switched off in the editor
                ov.SetVisible(false);
            }
            Debug.Log($"[StudyController] rig {boardRig.name} with guidance for {string.Join(", ", boards.Keys)}");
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
                if (typeIndex < 0 || typeIndex >= Types.Length || !boards.ContainsKey(Types[typeIndex])) { Debug.LogWarning("[StudyController] Unknown marker ID " + id); continue; }
                bool guidance = (id % 2) == 1;
                var b = boards[Types[typeIndex]];
                if (!direct && Time.time - b.lastDirect > holdSeconds) continue;   // only remembered for too long: ignore
                if (direct) b.lastDirect = Time.time;
                anySeen = true;

                // Rig onto the marker, then correct the distance with the depth sensor (scaled only in the screen plane).
                var t = vm.transform;
                var cam = Camera.main.transform;
                float k = DepthScale(cam.position, t.position);
                var rigPos = cam.position + (t.position - cam.position) * k;
                var n = GuidanceNudge.Offset;                                    // voice fine-tuning, board axes (right, up, away)
                rigPos += -t.forward * n.x + t.right * n.y - t.up * n.z;        // board right = marker -z, board up = marker +x
                boardRig.SetPositionAndRotation(rigPos, t.rotation);
                boardRig.localScale = new Vector3(k, 1f, k);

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
                Debug.Log($"[Guidance] board {b.type} {(want ? "SHOWN" : "hidden")} at {b.overlay.transform.position:F3}, scale {boardRig.localScale.x:F3}, camera at {Camera.main?.transform.position:F3} looking {Camera.main?.transform.forward:F2}");
                SendEvent(want ? "guidance_shown" : "guidance_hidden", b.type, want);
            }
            if (!anySeen && lastSeenKey != "") lastSeenKey = "";
            State = anySeen ? AppState.Found : (cameraLive ? AppState.Looking : AppState.NoCamera);
        }

        // ---- real distance: ratio of the depth sensor's distance to Vuforia's, smoothed (median of recent samples) ----
        readonly List<float> kSamples = new List<float>();
        float kNow = 1f, nextDepthLog;
        float DepthScale(Vector3 head, Vector3 marker)
        {
            if (!useDepthSensor) return 1f;
            var d = marker - head; float dv = d.magnitude;
            if (dv < 0.05f) return kNow;
            float dt = SpatialDepth.Raycast(head, d / dv, 4f);
            if (dt > 0.1f)
            {
                float k = dt / dv;
                if (k > 0.25f && k < 4f) { kSamples.Add(k); if (kSamples.Count > 15) kSamples.RemoveAt(0); }
            }
            if (kSamples.Count >= 3) { var sorted = new List<float>(kSamples); sorted.Sort(); kNow = sorted[sorted.Count / 2]; }
            if (Time.time >= nextDepthLog)
            {
                nextDepthLog = Time.time + 3f;
                Debug.Log($"[Depth] Vuforia {dv:F3} m, sensor {(dt > 0 ? dt.ToString("F3") + " m" : "no hit")}, scale used {kNow:F3} ({kSamples.Count} samples, {SpatialDepth.MeshCount} mesh pieces)");
            }
            return kNow;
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
