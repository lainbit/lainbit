import groovy.json.JsonOutput
import groovy.json.JsonSlurper
import java.util.Properties

plugins {
    id("com.android.application")
}

val signing = Properties().apply {
    rootDir.resolve("local.properties").takeIf(File::exists)?.reader()?.use(::load)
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

    signingConfigs {
        create("release") {
            val store = signing.getProperty("signing.store")
            storeFile = store?.let(::file) ?: getByName("debug").storeFile
            storePassword = signing.getProperty("signing.password") ?: getByName("debug").storePassword
            keyAlias = signing.getProperty("signing.alias") ?: getByName("debug").keyAlias
            keyPassword = signing.getProperty("signing.password") ?: getByName("debug").keyPassword
        }
    }

    buildTypes {
        debug {
            ndk { abiFilters += "x86_64" }
        }
        release {
            signingConfig = signingConfigs["release"]
            ndk { abiFilters += "arm64-v8a" }
        }
    }

    compileOptions {
        sourceCompatibility = JavaVersion.VERSION_17
        targetCompatibility = JavaVersion.VERSION_17
    }
}

val boards = listOf("enem", "fuvest", "unicamp", "unesp")
val bookletNames = rootDir.resolve("../../../frontend/src/Lainbit/Exam/Questions.purs")
val careerNames = rootDir.resolve("../../../frontend/src/Lainbit/Exam/Careers.purs")

fun namesIn(source: String): Map<String, String> =
    Regex("""(?:Tuple )?"(\w+)"(?: ->)? "([^"]+)"""").findAll(source).associate { it.groupValues[1] to it.groupValues[2] }

fun yearsIn(source: String, table: String): Map<String, List<Int>> =
    Regex("""Tuple "(\w+)" \[ ([\d, ]+) ]""")
        .findAll(source.substringAfter("\n$table = ").substringBefore("\n  ]"))
        .associate { match -> match.groupValues[1] to match.groupValues[2].split(", ").map(String::toInt) }

fun publicExams(index: List<Map<String, Any>>): List<Map<String, Any>> {
    val careers = careerNames.readText()
    val names = namesIn(careers) + namesIn(bookletNames.readText().substringAfter("\nexamName = ").substringBefore("\nsourceName"))
    val papers = Regex("""banca: "([^"]+)", years: (\w+)""").findAll(careers)
        .map { it.groupValues[1] to yearsIn(careers, it.groupValues[2]) }.toList()
    val cesgranrio = setOf("bb", "caixa", "basa", "banrisul", "cnu", "cnubloco4", "cnubloco8", "cnubloco8lp")

    fun bancaOf(exam: String, year: Int): String = when {
        exam == "bnb" && year >= 2024 -> "Cesgranrio"
        exam == "banese" && year >= 2025 -> "Cesgranrio"
        exam == "tjdft" && year >= 2022 -> "FGV"
        exam == "tjsp" -> "Vunesp"
        exam in cesgranrio -> "Cesgranrio"
        else -> papers.firstOrNull { (_, years) -> year in years[exam].orEmpty() }?.first ?: "Cebraspe"
    }

    return index.filter { it["area"] == "careers" }.map { shelf ->
        val exam = shelf["exam"] as String
        shelf + mapOf("name" to (names[exam] ?: exam.uppercase()), "banca" to bancaOf(exam, shelf["year"] as Int))
    }
}

val siteAssets by tasks.registering(Sync::class) {
    val site = rootDir.resolve("../../../frontend/public")
    val bank = site.resolve("questions")
    val shelf = layout.buildDirectory.dir("site")
    from(site.resolve("chime.wav"))
    from(bank) {
        into("questions")
        include(boards.map { "vestibular/$it/**" })
        include("concurso/**")
    }
    from(site.resolve("sisu")) { into("sisu") }
    from(site.resolve("anatomy")) {
        into("anatomy")
        include("*.bin", "manifest.json")
    }
    from(site.resolve("props")) { into("props") }
    into(shelf)
    inputs.files(bank.resolve("index.json"), bookletNames, careerNames)
    doLast {
        @Suppress("UNCHECKED_CAST")
        val index = JsonSlurper().parse(bank.resolve("index.json")) as List<Map<String, Any>>
        val known = index.filter { it["exam"] in boards }
        shelf.get().file("questions/index.json").asFile.writeText(JsonOutput.toJson(known))
        shelf.get().file("questions/concurso.json").asFile.writeText(JsonOutput.toJson(publicExams(index)))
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
