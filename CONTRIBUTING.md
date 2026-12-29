
## Prerequisites
- jdk 11+
- sbt
- VSCode or IntelliJ (with respective plugins: Metals/Scala)

Easiest to install these is via SDKMAN.  
Or chocolatey on Windows.

## Developing

```shell
sbt
sbt:flowrun> ~demo/fastLinkJS
```

Open `demo/target/web/public/main/index.html` manually  
or use VSCode Live Server  
or any "live reload" server...

## Standalone examples (GitHub Pages)

The [examples site](https://sacode387.github.io/FlowRun/) is in `docs/`, built with [flatmark](https://github.com/sake92/flatmark).
The Pages workflow builds the editor on every deploy, so its JS is not committed.

To preview the site, build the editor first, and again whenever you change it:

```shell
./scripts/update-docs.sh
flatmark serve -i docs
```

## Code organization
Project has 2 parts:
- interpreter, which contains all of the logic for the editor/interpreter
- editor, which contains all of the logic for the editor/interpreter
- demo, contains demo code that uses core

Core can be production-optimized with `core/fullLinkJS`.  
The JS code will be generated in `core\target\scala-3.1.0\flowrun-opt\main.js`.



