# resources/config - local configuration and preference files

All files in this folder are .gitignore'd (except README.md). This provides a
single location to track configuration/preference files so it can be easily
excluded when cleaning the repository of build files.

This folder is not intended to contain files that will be automatically
generated during a build, but only those that must be manually maintained

## Other locations for local configuration/preference files

Not all local preference files have been moved to this location, but the intent
is to move these, where possible, over time.

See also `/.gitignore` for other local preference files that may creep in.

* `/.vscode/` - Visual Studio Code preferences
* `/.vs/`
* `/.devcontainer/`
* `/compile_flags.txt` - Atom/Nuclide
* `/android/*/.idea`
* `/common/windows/delphi/tools/certificates/`

Use `git status --ignored` to get a list of candidate files.

## Known files in this folder

### sentry-dsns.inc.sh

For core developers, this file can be sourced from our shared secrets service,
and consists of Sentry development DSNs for each of the core projects. It has
the following form:

```
  export SENTRY_DSN_KEYMAN_ANDROID='https://aabbccddeeffaabbccddeeff01234567@o1234567.ingest.sentry.io/1234567'
  ...
```

The same environment variables are provided during CI with the release/test
DSNs. The release/test DSNs are not secret, but all the DSNs are kept out of the
repository to reduce error spam from forks and non-team builds.

The following environment variables are supported:
* `SENTRY_DSN_KEYMAN_ANDROID`
* `SENTRY_DSN_KEYMAN_IOS`
* `SENTRY_DSN_KEYMAN_DEVELOPER`
* `SENTRY_DSN_KEYMAN_LINUX`
* `SENTRY_DSN_KEYMAN_MAC`
* `SENTRY_DSN_KEYMAN_WEB`
* `SENTRY_DSN_KEYMAN_WINDOWS`
* `SENTRY_DSN_FIRSTVOICES_ANDROID`
* `SENTRY_DSN_FIRSTVOICES_IOS`
