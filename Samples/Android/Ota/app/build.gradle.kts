import java.util.Properties

plugins {
  id("com.android.application")
}

// The Soluling Cloud project comes from local.properties, which stays out of git:
//   soluling.projectGuid=<the GUID from the project's Manage page>
// Optional, for another Soluling Cloud: soluling.cdnUrl and soluling.apiUrl
val localProperties = Properties().apply {
  val file = rootProject.file("local.properties")

  if (file.exists())
    file.inputStream().use { load(it) }
}

fun solulingProperty(name: String) = localProperties.getProperty("soluling.$name", "").trim()

android {
  namespace = "com.soluling.drivingota"
  compileSdk = 37

  defaultConfig {
    applicationId = "com.soluling.drivingota"
    minSdk = 24
    targetSdk = 37
    versionCode = 1
    versionName = "1.0"

    buildConfigField("String", "SOLULING_PROJECT_GUID", "\"${solulingProperty("projectGuid")}\"")
    buildConfigField("String", "SOLULING_CDN_URL", "\"${solulingProperty("cdnUrl")}\"")
    buildConfigField("String", "SOLULING_API_URL", "\"${solulingProperty("apiUrl")}\"")
  }

  buildFeatures {
    buildConfig = true
  }

  compileOptions {
    sourceCompatibility = JavaVersion.VERSION_17
    targetCompatibility = JavaVersion.VERSION_17
  }
}

dependencies {
  // Over-the-air translation updates from Soluling Cloud
  implementation("com.soluling:ota:1.0.1")
}
