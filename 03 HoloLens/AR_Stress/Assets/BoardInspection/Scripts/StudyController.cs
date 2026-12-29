// Ties the HoloLens app together:
// - every board on the lab page has a Vuforia VuMark strip standing upright on its LEFT
//   (database ARStress_VuMark, template PCB_Check; website: strips.js);
// - the marker's ID says the board type and whether guidance is on:  id = 2*type + guidance  (type A=0, B=1, P=2),
//   so the app decides by itself, without any network connection;
// - the guidance is authored in the scene: BoardRig holds the marker and the board as reference images (hidden in the app)
//   and Guidance_A / _B / _P drawn on the board. The rig's origin and axes are the VuMark's (x = marker right = screen up,
//   y = towards the viewer, z = marker top = screen left), so moving the rig onto the marker puts the guidance on the board;
// - distance: Vuforia only knows the marker's assumed size; the real size on this screen comes from head movement
//   (motion parallax, see ParallaxScale); the rig is scaled in x and z (the screen plane) by real/Vuforia distance, never in y,
//   so the guidance stays on the screen and grows with a bigger screen without getting thicker;
// - guidance shows only while the marker is actually seen (with a short hold), so it can't linger when the next board appears;
// - reports a simple state for the StatusDot, logs a camera check every 5 s, and sends events to StudyLink (if connected).
// Rig geometry matches strips.js: marker 148.308 mm long (= board height), turned 90 deg anticlockwise; board 240 mm wide,
// its centre 158.62 mm right of the marker centre (the VuMark origin is 0.26 / 0.49 mm off the marker centre).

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
        [Tooltip("Work out how big the screen draws the marker from head movement (motion parallax), and correct the distance.")]
        public bool useParallaxScale = false;   // off: the strip is shown at its real size, so Vuforia's distance is right as it is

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

                // Rig onto the marker, then correct the distance with the screen scale (scaled only in the screen plane).
                var t = vm.transform;
                var cam = Camera.main.transform;
                float k = ParallaxScale(cam.position, t.position, direct, Types[typeIndex]);
                var rigPos = cam.position + (t.position - cam.position) * k;
                var n = GuidanceNudge.Offset;                                    // voice fine-tuning, board axes (right, up, away)
                rigPos += -t.forward * n.x + t.right * n.y - t.up * n.z;        // board right = marker -z, board up = marker +x
                boardRig.SetPositionAndRotation(rigPos, t.rotation);
                boardRig.localScale = new Vector3(k, 1f, k);                     // k = 1: no scaling (strip shown at its real size)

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

        // ---- real size of the screen from head movement (motion parallax) ----
        // Vuforia assumes the marker is printed at its declared size. If the screen draws it at s times that size,
        // Vuforia puts it 1/s too far along the line of sight: vuforia = cam + (real - cam) / s.
        // The real marker does not move, so as the head moves the wrong estimate drifts. With several head positions
        // c_i and Vuforia positions v_i we solve for the s that keeps  c_i + s (v_i - c_i)  in one place (least squares).
        // Natural head movement of 2-3 cm is enough. The result is kept (PlayerPrefs), as the screen doesn't change.
        readonly List<Vector3> pCam = new List<Vector3>(), pDir = new List<Vector3>();
        readonly List<float> sFits = new List<float>();
        float sNow = -1f, nextScaleLog, lastSample = -10f;
        string sampleBoard = "";
        float lastSpread, lastResidual;

        float ParallaxScale(Vector3 head, Vector3 marker, bool direct, string board)
        {
            if (!useParallaxScale) return 1f;
            if (sNow < 0f) sNow = PlayerPrefs.GetFloat("screen_scale", 1f);
            if (direct)
            {
                // the marker may have moved (another board, page scrolled): start a new set of samples
                if (board != sampleBoard || Time.time - lastSample > 2f) { pCam.Clear(); pDir.Clear(); sampleBoard = board; }
                if (pCam.Count == 0 || (head - pCam[pCam.Count - 1]).magnitude > 0.004f)
                {
                    pCam.Add(head); pDir.Add(marker - head);
                    if (pCam.Count > 200) { pCam.RemoveAt(0); pDir.RemoveAt(0); }
                }
                lastSample = Time.time;
                if (pCam.Count >= 12 && Time.frameCount % 15 == 0) Fit();
            }
            if (Time.time >= nextScaleLog)
            {
                nextScaleLog = Time.time + 3f;
                Debug.Log($"[Scale] screen scale used {sNow:F3} (Vuforia distance {(marker - head).magnitude:F3} m -> real {(marker - head).magnitude * sNow:F3} m); {pCam.Count} head positions, spread {lastSpread * 100f:F1} cm, last fits {sFits.Count}, residual {lastResidual * 1000f:F1} mm");
            }
            return sNow;
        }

        void Fit()
        {
            int n = pCam.Count;
            Vector3 cm = Vector3.zero, dm = Vector3.zero;
            for (int i = 0; i < n; i++) { cm += pCam[i]; dm += pDir[i]; }
            cm /= n; dm /= n;
            double cd = 0, dd = 0, spread = 0;
            for (int i = 0; i < n; i++)
            {
                var c = pCam[i] - cm; var d = pDir[i] - dm;
                cd += Vector3.Dot(c, d); dd += Vector3.Dot(d, d); spread += c.sqrMagnitude;
            }
            lastSpread = (float)Math.Sqrt(spread / n);
            if (lastSpread < 0.012f || dd < 1e-8) return;                       // head hardly moved: can't tell yet
            float s = (float)(-cd / dd);
            Vector3 m = cm + s * dm; double res = 0;
            for (int i = 0; i < n; i++) res += (pCam[i] + s * pDir[i] - m).sqrMagnitude;
            lastResidual = (float)Math.Sqrt(res / n);
            if (s < 0.25f || s > 4f || lastResidual > 0.015f) return;          // implausible or noisy: ignore
            sFits.Add(s); if (sFits.Count > 9) sFits.RemoveAt(0);
            var sorted = new List<float>(sFits); sorted.Sort();
            float med = sorted[sorted.Count / 2];
            if (Mathf.Abs(med - sNow) > 0.005f) { sNow = med; PlayerPrefs.SetFloat("screen_scale", sNow); PlayerPrefs.Save(); }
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
