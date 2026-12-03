#!/usr/bin/env bash
## START STANDARD BUILD SCRIPT INCLUDE
# adjust relative paths as necessary
THIS_SCRIPT="$(readlink -f "${BASH_SOURCE[0]}")"
. "${THIS_SCRIPT%/*}/../../../../resources/build/builder-full.inc.sh"
## END STANDARD BUILD SCRIPT INCLUDE


builder_describe \
  "Pinyin Input Method eXtension (IMX)" \
  @/common/include \
  clean configure build test publish \
  :x86 :x64 :arm64
builder_parse "$@"

#-------------------------------------------------------------------------------------------------------------------

source "$KEYMAN_ROOT/resources/build/win/environment.inc.sh"
WIN32_TARGET="$WIN32_TARGET_PATH/KeymnIMX.dll"
X64_TARGET="$X64_TARGET_PATH/KeymnIMX.x64.dll"
ARM64_TARGET="$ARM64_TARGET_PATH/KeymnIMX.arm64.dll"

CS_PINYIN_IMX_ROOT="${THIS_SCRIPT%/*}"
CS_PINYIN_IMX_BUILD="$CS_PINYIN_IMX_ROOT/build/"

builder_describe_outputs \
  configure    /resources/build/win/delphi_environment_generated.inc.sh \
  build:x86    /developer/src/imx/cs_pinyin/$WIN32_TARGET \
  build:x64    /developer/src/imx/cs_pinyin/$X64_TARGET \
  build:arm64  /developer/src/imx/cs_pinyin/$ARM64_TARGET \

#-------------------------------------------------------------------------------------------------------------------

function do_clean_x86() {
  vs_msbuild KeymanIMX.vcxproj //t:Clean //p:Platform=Win32
  clean_windows_project_files
}

function do_clean_x64() {
  vs_msbuild KeymanIMX.vcxproj //t:Clean //p:Platform=x64
  clean_windows_project_files
}

function do_clean_arm64() {
  vs_msbuild KeymanIMX.vcxproj //t:Clean //p:Platform=arm64
  clean_windows_project_files
}


function do_build_x86() {
  create-windows-output-folders
  build_version.res
  vs_msbuild KeymanIMX.vcxproj //t:Build "//p:Platform=Win32"
  mkdir -p "$CS_PINYIN_IMX_BUILD"
  cp "$WIN32_TARGET" "$CS_PINYIN_IMX_BUILD"
  #builder_if_release_build_level cp "$WIN32_TARGET_PATH/KeymnIMX.pdb" "$CS_PINYIN_IMX_BUILD"
}

function do_build_x64() {
  create-windows-output-folders
  build_version.res
  vs_msbuild KeymanIMX.vcxproj //t:Build "//p:Platform=x64"
  mkdir -p "$CS_PINYIN_IMX_BUILD"
  cp "$X64_TARGET" "$CS_PINYIN_IMX_BUILD"
  #builder_if_release_build_level cp "$X64_TARGET_PATH/KeymnIMX.x64.pdb" "$CS_PINYIN_IMX_BUILD"
}

function do_build_arm64() {
  create-windows-output-folders
  build_version.res
  vs_msbuild KeymanIMX.vcxproj //t:Build "//p:Platform=arm64"
  mkdir -p "$CS_PINYIN_IMX_BUILD"
  cp "$ARM64_TARGET" "$CS_PINYIN_IMX_BUILD"
  #builder_if_release_build_level cp "$ARM64_TARGET_PATH/KeymnIMX.arm64.pdb" "$CS_PINYIN_IMX_BUILD"
}


function do_publish_x86() {
  wrap-signcode //d "Keyman Engine for Windows" "$CS_PINYIN_IMX_BUILD/KeymnIMX.dll"
  #wrap-symstore "$CS_PINYIN_IMX_BUILD/KeymnIMX.dll" //t cs_pinyin
  #wrap-symstore "$CS_PINYIN_IMX_BUILD/KeymnIMX.pdb" //t cs_pinyin
}

function do_publish_x64() {
  wrap-signcode //d "Keyman Engine for Windows" "$CS_PINYIN_IMX_BUILD/KeymnIMX.x64.dll"
  #wrap-symstore "$CS_PINYIN_IMX_BUILD/KeymnIMX.x64.dll" //t cs_pinyin
  #wrap-symstore "$CS_PINYIN_IMX_BUILD/KeymnIMX.x64.pdb" //t cs_pinyin
}

function do_publish_arm64() {
  wrap-signcode //d "Keyman Engine for Windows" "$CS_PINYIN_IMX_BUILD/KeymnIMX.arm64.dll"
  #wrap-symstore "$CS_PINYIN_IMX_BUILD/KeymnIMX.arm64.dll" //t cs_pinyin
  #wrap-symstore "$CS_PINYIN_IMX_BUILD/KeymnIMX.arm64.pdb" //t cs_pinyin
}

builder_run_action clean:x86        do_clean_x86
builder_run_action clean:x64        do_clean_x64
builder_run_action clean:arm64      do_clean_arm64

builder_run_action configure        configure_windows_build_environment

builder_run_action build:x86        do_build_x86
builder_run_action build:x64        do_build_x64
builder_run_action build:arm64      do_build_arm64

#builder_run_action test:x86         do_test Win32
#builder_run_action test:x64         do_test x64
#builder_run_action test:arm64       do_test arm64

builder_run_action publish:x86      do_publish_x86
builder_run_action publish:x64      do_publish_x64
builder_run_action publish:arm64    do_publish_arm64
