# Bundled node.js

We bundle node with Keyman Developer. As of Keyman 20, the node distributable files
are stored at https://downloads.keyman.com/windows/deps/node/ and downloaded
during a release build.

The version to be downloaded is retrieved from the root package.json.

Note that if we change the node version, we will need to rebuild the binary
modules in /developer/src/server/src/win32/ to match the NAPI version.

# Updating the node version

1. Open https://nodejs.org/en/download/
2. Download Windows Binary (.zip), 64-bit.
3. Extract the zip, and upload the following files from it to
   https://downloads.keyman.com/windows/deps/node/<version>:
   * node.exe
   * LICENSE
   * CHANGELOG.md
   * README.md
