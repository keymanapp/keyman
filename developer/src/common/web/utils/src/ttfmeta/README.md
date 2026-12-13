This was originally npmjs package ttfmeta. The source was deleted from GitHub,
so we moved to use it locally so we could maintain it. The source has since been
restored on GitHub, but we have now diverged.

Note: as of Dec 2026, the upstream version has bugs around use of DataView and
Buffer -- byteOffset is critical for compatibility across Node.js versions.
