plugins {
    id("com.android.application")
}

android {
    namespace = "lainbit"
    compileSdk = 36

    defaultConfig {
        applicationId = "bit.lain.app"
        minSdk = 33
        targetSdk = 36
        versionCode = 1
        versionName = "0.1.0"
    }

    compileOptions {
        sourceCompatibility = JavaVersion.VERSION_17
        targetCompatibility = JavaVersion.VERSION_17
    }
}

dependencies {
    implementation("com.google.android.flexbox:flexbox:3.0.0")
    implementation("androidx.core:core:1.13.1")
}
