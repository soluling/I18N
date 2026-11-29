// Initializes over-the-air translation updates from Soluling Cloud, and recreates the activity on
// the screen when new translations arrive, so that they show at once.
package com.soluling.drivingota

import android.app.Activity
import android.app.Application
import android.os.Bundle
import com.soluling.ota.SolulingOta

class DrivingApplication : Application() {
  // The activity on the screen
  private var resumedActivity: Activity? = null

  override fun onCreate() {
    super.onCreate()
    trackResumedActivity()

    // Without a project GUID, the application uses its built-in translations only
    val guid = BuildConfig.SOLULING_PROJECT_GUID

    if (guid.isEmpty())
      return

    val options = SolulingOta.Options(guid)
      // The sample checks every time it starts. Leave this out in your application: it then checks once a day.
      .setCheckInterval(0)
      // Texts already on the screen don't change, so show the new translations by recreating the activity
      .setListener { resumedActivity?.recreate() }

    if (BuildConfig.SOLULING_CDN_URL.isNotEmpty())
      options.setCdnUrl(BuildConfig.SOLULING_CDN_URL)

    if (BuildConfig.SOLULING_API_URL.isNotEmpty())
      options.setApiUrl(BuildConfig.SOLULING_API_URL)

    SolulingOta.initialize(this, options)
  }

  private fun trackResumedActivity() {
    registerActivityLifecycleCallbacks(object : ActivityLifecycleCallbacks {
      override fun onActivityResumed(activity: Activity) {
        resumedActivity = activity
      }

      override fun onActivityPaused(activity: Activity) {
        if (resumedActivity === activity)
          resumedActivity = null
      }

      override fun onActivityCreated(activity: Activity, savedInstanceState: Bundle?) {}
      override fun onActivityStarted(activity: Activity) {}
      override fun onActivityStopped(activity: Activity) {}
      override fun onActivitySaveInstanceState(activity: Activity, outState: Bundle) {}
      override fun onActivityDestroyed(activity: Activity) {}
    })
  }
}
