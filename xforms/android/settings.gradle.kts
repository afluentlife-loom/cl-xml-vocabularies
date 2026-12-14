// xforms/android — the Android project the Compose emitter's output is built
// in (internal record of 2026-10-26 C3, 2026-10-26). A TEMPLATE: xforms/tools/compose-project.lisp
// copies it and writes the generated Kotlin (compose.xsl's runtime and view)
// into app/src/main/kotlin/xforms/generated/ of the copy.
pluginManagement {
    repositories {
        google()
        mavenCentral()
        gradlePluginPortal()
    }
}
dependencyResolutionManagement {
    repositoriesMode.set(RepositoriesMode.FAIL_ON_PROJECT_REPOS)
    repositories {
        google()
        mavenCentral()
    }
}
rootProject.name = "xforms-compose"
include(":app")
