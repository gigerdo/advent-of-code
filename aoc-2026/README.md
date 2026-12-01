# plusi project

A starting plusi project. It builds with the `plusilang` Gradle plugin, runs `src/hello/main.plu`, and includes a starter test in `src/hello/hello_test.plu`.

## Requirements

- JDK 17 or newer (tested with JDK 25). The bundled Gradle wrapper uses Gradle 9.9.3.
- Plugin `plusilang` from this project's public GitLab Maven registry (no token required). The version is `latest.integration`, the newest published commit. Set `plusilangVersion` in `~/.gradle/gradle.properties` (or `PLUSILANG_VERSION`) to pin a commit.

## Run, Test, and Build

```
./gradlew run
```

That prints `Hello world!`.

```
./gradlew test
./gradlew test --filter=testGreet
```

Runs all `fun test*[]: Null` functions across modules under `src/`. `./gradlew build` compiles, runs tests, and packages each module into `build/libs/<module>.jar`.

## Layout

`plusi.sourceFolder` is `src`. `plusi.mainModule` is the directory name under that folder, and that directory holds `@.plusimodule`. `run` starts the file in that module that defines `fun main`.

## Dependencies and Standard Library

Java libraries and published plusi libraries (such as the standard library `dev.giger.lang:common:latest.integration`) are declared under `dependencies:` in `@.plusimodule`. `build.gradle` resolves them from the GitLab Maven registry (when `gitLabPrivateToken` or `GITLAB_TOKEN` is set), `mavenLocal()`, and `mavenCentral()` and puts them on the compile, test, and run classpath:

```
module "hello"

dependencies:
	"dev.giger.lang:common:latest.integration"
	"com.google.guava:guava:32.1.3-jre"
```

`dev.giger.lang:common` provides shared plusi helpers in the `common` module (`assertTrue`, `assertFalse`, `assertEquals`, `fail`, `map`, `filter`, `when`, `ifElse`, `read`, `write`, `lines`, `join`, `Pair`, and more).

## Standalone CLI

You can also work with this project directly via the standalone `plusi` CLI jar (published to the GitLab generic package registry as `plusi-cli/latest/plusi-cli.jar` or built locally with `./gradlew cliJar`):

```
java -jar plusi-cli.jar -check src
java -jar plusi-cli.jar -run -module hello src
java -jar plusi-cli.jar -test src
java -jar plusi-cli.jar -inspect --json src
```
