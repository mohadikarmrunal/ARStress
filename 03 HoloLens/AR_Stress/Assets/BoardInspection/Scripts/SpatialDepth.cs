// Distance to the real screen from the HoloLens depth sensor (spatial mesh).
// Builds invisible mesh colliders from the XR meshing subsystem (layer 31) and lets StudyController raycast
// along the line from the head to the marker: where that line hits the room surface is where the screen really is.
// Vuforia alone can only guess the distance from the marker's assumed size, so a bigger or smaller screen would put
// the guidance in front of or behind it. With this, the guidance lies on the screen whatever its size.

using System.Collections.Generic;
using UnityEngine;
using UnityEngine.XR;
using UnityEngine.XR.Management;

namespace ARStress.BoardInspection
{
    public class SpatialDepth : MonoBehaviour
    {
        public const int Layer = 31;
        [Tooltip("Seconds between mesh updates.")]
        public float updateInterval = 1f;

        static SpatialDepth instance;
        XRMeshSubsystem meshing;
        readonly List<MeshInfo> infos = new List<MeshInfo>();
        readonly Dictionary<MeshId, MeshCollider> colliders = new Dictionary<MeshId, MeshCollider>();
        readonly HashSet<MeshId> pending = new HashSet<MeshId>();
        float next;
        bool warned;

        public static int MeshCount => instance != null ? instance.colliders.Count : 0;

        void Awake() { instance = this; }

        void Update()
        {
            if (meshing == null)
            {
                var loader = XRGeneralSettings.Instance != null && XRGeneralSettings.Instance.Manager != null ? XRGeneralSettings.Instance.Manager.activeLoader : null;
                meshing = loader != null ? loader.GetLoadedSubsystem<XRMeshSubsystem>() : null;
                if (meshing == null) { if (!warned && Time.time > 10f) { warned = true; Debug.LogWarning("[Depth] no meshing subsystem: using Vuforia's distance only"); } return; }
                if (!meshing.running) meshing.Start();
                Debug.Log("[Depth] spatial mesh started");
            }
            if (Time.time < next) return;
            next = Time.time + updateInterval;
            if (!meshing.TryGetMeshInfos(infos)) return;
            foreach (var info in infos)
            {
                if (info.ChangeState == MeshChangeState.Removed)
                {
                    if (colliders.TryGetValue(info.MeshId, out var c)) { Destroy(c.gameObject); colliders.Remove(info.MeshId); }
                    continue;
                }
                if (info.ChangeState == MeshChangeState.Unchanged && colliders.ContainsKey(info.MeshId)) continue;
                if (pending.Contains(info.MeshId)) continue;
                if (!colliders.TryGetValue(info.MeshId, out var col))
                {
                    var go = new GameObject("SpatialMesh " + info.MeshId) { layer = Layer };
                    go.transform.SetParent(transform, false);
                    go.AddComponent<MeshFilter>().sharedMesh = new Mesh();
                    col = go.AddComponent<MeshCollider>();
                    colliders[info.MeshId] = col;
                }
                pending.Add(info.MeshId);
                var mesh = col.GetComponent<MeshFilter>().sharedMesh;
                meshing.GenerateMeshAsync(info.MeshId, mesh, col, MeshVertexAttributes.None, r => pending.Remove(r.MeshId));
            }
        }

        /// <summary>Distance from origin along dir to the nearest room surface, or -1 if none (within maxDistance).</summary>
        public static float Raycast(Vector3 origin, Vector3 dir, float maxDistance = 4f)
        {
            return Physics.Raycast(origin, dir, out var hit, maxDistance, 1 << Layer, QueryTriggerInteraction.Ignore) ? hit.distance : -1f;
        }
    }
}
