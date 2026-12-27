using System; // needed for awaiting Windows APIs (WindowsRuntimeSystemExtensions)
using System.Collections;
using System.Collections.Generic;
using UnityEngine;

public class EyeTrackingLauncher : MonoBehaviour
{
    // Start is called before the first frame update
    void Start()
    {
        LaunchEyeTracking();
    }

    public void LaunchEyeTracking()
    {
    #if WINDOWS_UWP
        UnityEngine.WSA.Application.InvokeOnUIThread(async () =>
        {
            bool result = await global::Windows.System.Launcher.LaunchUriAsync(new System.Uri("ms-hololenssetup://EyeTracking"));
            if (!result)
            {
                Debug.LogError("Launching URI failed to launch.");
            }
        }, false);
    #else
        Debug.LogError("Launching eye tracking not supported outside of Windows UWP.");
    #endif
    }
}
