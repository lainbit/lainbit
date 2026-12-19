import groovy.json.JsonOutput
import groovy.json.JsonSlurper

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

val boards = listOf("enem", "fuvest", "unicamp", "unesp")
val props = listOf(
    "Biology", "Career", "Chemistry", "Geography", "History", "Physics", "Portuguese", "SchoolMath", "Society",
    "Writing", "flask", "pencil",
)

val siteAssets by tasks.registering(Sync::class) {
    val site = rootDir.resolve("../../../frontend/public")
    val bank = site.resolve("questions")
    val shelf = layout.buildDirectory.dir("site")
    from(site.resolve("chime.wav"))
    from(bank) {
        into("questions")
        include(boards.map { "vestibular/$it/**" })
    }
    from(site.resolve("sisu")) { into("sisu") }
    from(site.resolve("props")) {
        into("props")
        include(props.map { "$it.webp" })
    }
    into(shelf)
    inputs.file(bank.resolve("index.json"))
    doLast {
        val index = JsonSlurper().parse(bank.resolve("index.json")) as List<*>
        val known = index.filter { (it as Map<*, *>)["exam"] in boards }
        shelf.get().file("questions/index.json").asFile.writeText(JsonOutput.toJson(known))
    }
}

android.sourceSets["main"].assets.srcDir(layout.buildDirectory.dir("site").get().asFile)

tasks.named("preBuild") {
    dependsOn(siteAssets)
}

dependencies {
    implementation("com.google.android.flexbox:flexbox:3.0.0")
    implementation("androidx.core:core:1.13.1")
}
