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

val questions by tasks.registering(Sync::class) {
    val bank = rootDir.resolve("../../../frontend/public/questions")
    val shelf = layout.buildDirectory.dir("bank/questions")
    from(bank) {
        include(boards.map { "vestibular/$it/**" })
        exclude("**/items.json")
    }
    into(shelf)
    inputs.file(bank.resolve("index.json"))
    doLast {
        val index = JsonSlurper().parse(bank.resolve("index.json")) as List<*>
        val known = index.filter { (it as Map<*, *>)["exam"] in boards }
        shelf.get().file("index.json").asFile.writeText(JsonOutput.toJson(known))
    }
}

android.sourceSets["main"].assets.srcDir(layout.buildDirectory.dir("bank").get().asFile)

tasks.named("preBuild") {
    dependsOn(questions)
}

dependencies {
    implementation("com.google.android.flexbox:flexbox:3.0.0")
    implementation("androidx.core:core:1.13.1")
}
