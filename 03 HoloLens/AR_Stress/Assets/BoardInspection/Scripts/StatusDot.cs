// A small dot in the top-right corner of the view, so the experimenter can see that the app is running.
//   amber, slowly pulsing = running, looking for a board
//   green                 = a board's marker strip is seen (guidance placed)
//   blue                  = the camera delivers no pictures to Vuforia
//   red                   = something went wrong (e.g. Vuforia or the strip targets could not start)
// No text, so it doesn't distract participants. Follows the head (fixed in the corner of the view).

using UnityEngine;

namespace ARStress.BoardInspection
{
    public class StatusDot : MonoBehaviour
    {
        public StudyController controller;
        [Tooltip("Position in front of the eyes, in metres: right, up, forward. HoloLens 2 shows about 0.47 x 0.31 m at 0.6 m.")]
        public Vector3 viewOffset = new Vector3(0.13f, 0.07f, 0.6f);   // upper right, well inside the view (the old lower-right spot mirrored upwards)
        public float size = 0.008f;

        static readonly Color Amber = new Color(1f, 0.72f, 0.1f), Green = new Color(0.2f, 0.95f, 0.35f), Red = new Color(1f, 0.2f, 0.2f), Blue = new Color(0.25f, 0.5f, 1f);

        Transform dot;
        Material mat;

        void Start()
        {
            if (controller == null) controller = FindObjectOfType<StudyController>();
            var cam = Camera.main;
            var go = GameObject.CreatePrimitive(PrimitiveType.Sphere);
            go.name = "StatusDot";
            Destroy(go.GetComponent<Collider>());
            mat = new Material(Shader.Find("Sprites/Default"));
            go.GetComponent<Renderer>().sharedMaterial = mat;
            dot = go.transform;
            if (cam != null) dot.SetParent(cam.transform, false);
            dot.localPosition = viewOffset;
            dot.localScale = Vector3.one * size;
        }

        void Update()
        {
            if (mat == null) return;
            var state = controller != null ? controller.State : StudyController.AppState.Error;
            Color c;
            switch (state)
            {
                case StudyController.AppState.Found: c = Green; break;
                case StudyController.AppState.Error: c = Red; break;
                case StudyController.AppState.NoCamera: c = Blue; break;
                default: c = Amber * (0.55f + 0.45f * Mathf.Abs(Mathf.Sin(Time.time * 1.5f))); c.a = 1f; break;  // pulse = alive
            }
            mat.color = c;
        }
    }
}
