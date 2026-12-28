// Ties the HoloLens app together (VuMark version):
// - every board on the lab page sits inside a Vuforia VuMark frame (database ARStress_Strips, template arstress_framevumark);
// - the frame's ID says the board type and whether guidance is on:  id = 2*type + guidance  (type A=0, B=1, P=2),
//   so the app decides by itself, without any network connection;
// - the frame's origin is the board's centre, so the guidance (BoardOverlay) is placed there, at the board's real size;
// - guidance shows only while the frame is actually seen (with a short hold), so it can't linger when the next board appears;
// - reports a simple state for the StatusDot and sends events to StudyLink (if connected) for logging.
// Must match make_frame_vumark.py / strips.js: frame 1100 x 630 units incl. clear space = 0.3046 m wide, board 780 units = 0.216 m.

using System;
using System.Collections.Generic;
using UnityEngine;
using Vuforia;

namespace ARStress.BoardInspection
{
    public class StudyController : MonoBehaviour
    {
        [Header("VuMark database (StreamingAssets)")]
        public string databasePath = "Vuforia/ARStress_Strips.xml";
        public string templateName = "arstress_framevumark";

        [Tooltip("Real width of the board on the monitor in metres (BOARD_MM in strips.js).")]
        public float boardWidth = 0.216f;
        [Tooltip("Seconds the guidance stays after the frame was last seen.")]
        public float holdSeconds = 0.3f;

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
                template.gameObject.name = "VuMark_Frame";
                State = AppState.Looking;
                Debug.Log($"[StudyController] VuMark template {templateName} from {databasePath} ready, size {template.GetSize()}");
                try
                {
                    var d = VuforiaBehaviour.Instance.ObserverFactory.CreateVuMarkBehaviour("Vuforia/PCB_Check.xml", "PCB_Check");
                    d.gameObject.name = "VuMark_PCBTest";
                    Debug.Log($"[Test] PCB_Check test VuMark ready, size {d.GetSize()}");
                }
                catch (Exception e) { Debug.LogWarning("[Test] PCB_Check test VuMark not loaded: " + e.Message); }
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
                if (vm.TargetStatus.Status != Status.TRACKED) continue;          // seen right now, not just remembered
                if (vm.TargetName == "PCB_Check") { anySeen = true; ShowTestSquare(vm); continue; }   // Illustrator-made test marker
                int id = (int)vm.InstanceId.NumericValue;
                int typeIndex = id / 2;
                if (typeIndex < 0 || typeIndex >= Types.Length) { Debug.LogWarning("[StudyController] Unknown frame ID " + id); continue; }
                bool guidance = (id % 2) == 1;
                var b = boards[Types[typeIndex]];
                anySeen = true;

                // Board centre = VuMark origin; overlay XY plane -> VuMark XZ plane, facing the viewer (+Z = image top).
                b.overlay.transform.SetPositionAndRotation(
                    vm.transform.TransformPoint(Vector3.up * 0.001f / Mathf.Max(1e-6f, vm.transform.lossyScale.y)),
                    vm.transform.rotation * Quaternion.Euler(90f, 0f, 0f));
                b.overlay.transform.localScale = Vector3.one;

                if (guidance) b.lastSeen = Time.time;
                else b.lastSeen = -10f;                                          // frame says "off": hide at once

                string key = Types[typeIndex] + (guidance ? "+" : "-");
                if (key != lastSeenKey) { lastSeenKey = key; SendEvent("frame_seen", Types[typeIndex], guidance); Debug.Log($"[StudyController] Frame ID {id}: board {Types[typeIndex]}, guidance {(guidance ? "on" : "off")}"); }
            }

            foreach (var b in boards.Values)
            {
                bool want = Time.time - b.lastSeen <= holdSeconds;
                if (want == b.shown) continue;
                b.shown = want;
                b.overlay.SetVisible(want);
                SendEvent(want ? "guidance_shown" : "guidance_hidden", b.type, want);
            }
            if (!anySeen && lastSeenKey != "" ) lastSeenKey = "";
            if (testSquare != null && Time.time - testLastSeen > 0.5f) testSquare.SetActive(false);
            State = anySeen ? AppState.Found : (cameraLive ? AppState.Looking : AppState.NoCamera);
        }

        // ---- test marker (PCB_Check VuMark, Illustrator-made): a green square on it, to check recognition on the monitor ----
        GameObject testSquare;
        float testLastSeen = -10f;
        void ShowTestSquare(VuMarkBehaviour vm)
        {
            if (testSquare == null)
            {
                testSquare = GameObject.CreatePrimitive(PrimitiveType.Quad);
                testSquare.name = "TestSquare";
                Destroy(testSquare.GetComponent<Collider>());
                var m = new Material(Shader.Find("Sprites/Default")); m.color = new Color(0.2f, 1f, 0.35f, 0.55f);
                testSquare.GetComponent<Renderer>().sharedMaterial = m;
                Debug.Log("[Test] PCB_Check marker SEEN, id " + (vm.InstanceId != null ? vm.InstanceId.NumericValue.ToString() : "?"));
            }
            testSquare.transform.SetPositionAndRotation(vm.transform.position, vm.transform.rotation * Quaternion.Euler(90f, 0f, 0f));
            testSquare.transform.localScale = new Vector3(0.15f, 0.06443f, 1f);   // quad X = marker width, quad Y -> marker depth after the 90 deg turn
            testSquare.SetActive(true);
            testLastSeen = Time.time;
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
