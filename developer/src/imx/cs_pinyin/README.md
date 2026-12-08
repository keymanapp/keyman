
This project provides an Input Method Composition (IMX) window with a DLL
interface used by the Simplified Chinese `cs_pinyin` keyboard. The output
artifacts are `KeymnIMX.dll`, `KeymnIMX.x64.dll`, and `KeymnIMX.arm64.dll`.

## Building and signing

If the DLL needs to be updated for use with the `cs_pinyin` keyboard, build it
from this repository, then manually add the files to the keyboard repository,
following the usual process for keyboard updates.

To create a signed build, create a branch and pull request, then use the build
bot to create a release with `Build-bot: release:developer`. The output files will be found in teamcity under the `Artifacts` tab, in the directory `bin/imx`

### Build locally

The DLL can be built and signed locally with `./build.sh build publish`. This
uses your local certificate, so the build can only be tested on your local
machine.
