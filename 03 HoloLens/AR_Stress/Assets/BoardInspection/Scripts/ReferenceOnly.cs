// Marks reference images in the scene (the marker and the board as the website shows them). They are only there to
// line up the guidance in the editor; in the app they are hidden.
using UnityEngine;

namespace ARStress.BoardInspection
{
    public class ReferenceOnly : MonoBehaviour
    {
        void Awake() { foreach (var r in GetComponentsInChildren<Renderer>(true)) r.enabled = false; }
    }
}
