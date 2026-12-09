#!/usr/bin/env bash

# This script is used by build.sh

isFileX64() {
  [[ $(file -b "$1" | grep x86-64) ]] && echo 1 || echo 0
}

isNodeX64() {
  isFileX64 "$(which node)"
}

#
# Build hetrodo-node-hide-console-window-napi
#
do_build_console_addon() {
  builder_echo "Building console addon with $(which node)"
  local HIDECONSOLE_TARGET=node-hide-console-window.node
  local HIDECONSOLE_SRC_TARGET="$KEYMAN_ROOT/developer/src/server/src/win32/console/$HIDECONSOLE_TARGET"
  local HIDECONSOLE_BIN_TARGET="$KEYMAN_ROOT/developer/src/server/build/src/win32/console/$HIDECONSOLE_TARGET"

  mkdir -p "$(dirname "$HIDECONSOLE_BIN_TARGET")"

  pushd "$KEYMAN_ROOT/developer/src/server/src/win32/console/addon-src"
  rm -rf build
  "$KEYMAN_ROOT/node_modules/.bin/node-gyp" clean configure build --arch=x64 --silent --enable_pgo_use=false --clang=0
  cp build/Release/node-hide-console-window.node "$HIDECONSOLE_SRC_TARGET"
  cp build/Release/node-hide-console-window.node "$HIDECONSOLE_BIN_TARGET"
  popd

  #
  # Sanity check
  #

  [[ $(isFileX64 "$HIDECONSOLE_BIN_TARGET") == 1 ]] || builder_die "$HIDECONSOLE_TARGET should be 64-bit"
}

#
# Build node-windows-trayicon
#
do_build_trayicon_addon() {
  builder_echo "Building trayicon addon with $(which node)"
  local TRAYICON_TARGET=addon.node
  local TRAYICON_SRC_TARGET="$KEYMAN_ROOT/developer/src/server/src/win32/trayicon/$TRAYICON_TARGET"
  local TRAYICON_BIN_TARGET="$KEYMAN_ROOT/developer/src/server/build/src/win32/trayicon/$TRAYICON_TARGET"

  mkdir -p "$(dirname "$TRAYICON_BIN_TARGET")"

  pushd "$KEYMAN_ROOT/developer/src/server/src/win32/trayicon/addon-src"
  rm -rf build
  npm ci
  "$KEYMAN_ROOT/node_modules/.bin/node-gyp" clean configure build --arch=x64 --silent --enable_pgo_use=false --clang=0
  cp build/Release/addon.node "$TRAYICON_SRC_TARGET"
  cp build/Release/addon.node "$TRAYICON_BIN_TARGET"
  popd

  #
  # Sanity check
  #

  [[ $(isFileX64 "$TRAYICON_BIN_TARGET") == 1 ]] || builder_die "$TRAYICON_TARGET should be 64-bit"
}

do_build_addons() {
  if (( ! $(isNodeX64) )); then
    builder_die "x64 version of node.exe required"
  fi

  do_build_trayicon_addon
  do_build_console_addon
}
