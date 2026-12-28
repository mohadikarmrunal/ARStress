// Fine-tunes where the guidance sits on the board, by voice, while wearing the HoloLens:
//   "move up" / "move down" / "move left" / "move right"  -> 2 mm in the board plane
//   "closer" / "further"                                   -> 2 mm towards / away from the viewer
//   "reset position"                                       -> back to the calculated position
// The offset is kept between runs (PlayerPrefs) and written to the log, so it can be built into
// StudyController (boardFromMarker) once it is right. Needs the Microphone capability.

using UnityEngine;
#if UNITY_WSA || UNITY_STANDALONE_WIN
using UnityEngine.Windows.Speech;
#endif

namespace ARStress.BoardInspection
{
    public class GuidanceNudge : MonoBehaviour
    {
        [Tooltip("Step per command, metres.")]
        public float step = 0.002f;

        /// <summary>Offset in board axes (metres): x = board right, y = board up, z = away from the viewer.</summary>
        public static Vector3 Offset { get; private set; }

        public static event System.Action Changed;

#if UNITY_WSA || UNITY_STANDALONE_WIN
        KeywordRecognizer recognizer;
#endif

        void Awake()
        {
            Offset = new Vector3(PlayerPrefs.GetFloat("nudge_x", 0f), PlayerPrefs.GetFloat("nudge_y", 0f), PlayerPrefs.GetFloat("nudge_z", 0f));
            Debug.Log($"[Nudge] start offset (mm) right {Offset.x * 1000:F0}, up {Offset.y * 1000:F0}, away {Offset.z * 1000:F0}");
        }

        void Start()
        {
#if UNITY_WSA || UNITY_STANDALONE_WIN
            try
            {
                recognizer = new KeywordRecognizer(new[] { "move up", "move down", "move left", "move right", "closer", "further", "reset position" });
                recognizer.OnPhraseRecognized += e => Apply(e.text);
                recognizer.Start();
                Debug.Log("[Nudge] voice commands ready");
            }
            catch (System.Exception ex) { Debug.LogWarning("[Nudge] voice commands not available: " + ex.Message); }
#endif
        }

        void OnDestroy()
        {
#if UNITY_WSA || UNITY_STANDALONE_WIN
            if (recognizer != null) { if (recognizer.IsRunning) recognizer.Stop(); recognizer.Dispose(); }
#endif
        }

        void Apply(string cmd)
        {
            var o = Offset;
            switch (cmd)
            {
                case "move up": o.y += step; break;
                case "move down": o.y -= step; break;
                case "move left": o.x -= step; break;
                case "move right": o.x += step; break;
                case "closer": o.z -= step; break;
                case "further": o.z += step; break;
                case "reset position": o = Vector3.zero; break;
            }
            Offset = o;
            PlayerPrefs.SetFloat("nudge_x", o.x); PlayerPrefs.SetFloat("nudge_y", o.y); PlayerPrefs.SetFloat("nudge_z", o.z); PlayerPrefs.Save();
            Debug.Log($"[Nudge] '{cmd}' -> offset (mm) right {o.x * 1000:F0}, up {o.y * 1000:F0}, away {o.z * 1000:F0}");
            Changed?.Invoke();
        }
    }
}
