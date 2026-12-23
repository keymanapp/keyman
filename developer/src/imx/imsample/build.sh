#!/usr/bin/env bash
## START STANDARD BUILD SCRIPT INCLUDE
# adjust relative paths as necessary
THIS_SCRIPT="$(readlink -f "${BASH_SOURCE[0]}")"
. "${THIS_SCRIPT%/*}/../../../../resources/build/builder-full.inc.sh"
## END STANDARD BUILD SCRIPT INCLUDE

builder_describe \
  "Sample Input Method eXtension (IMX)" \
  @/common/include \
  clean configure build test publish \
  :x86 :x64 :arm64
builder_parse "$@"

#-------------------------------------------------------------------------------------------------------------------

source "$KEYMAN_ROOT/resources/build/win/environment.inc.sh"
WIN32_TARGET="$WIN32_TARGET_PATH/imsample.dll"
X64_TARGET="$X64_TARGET_PATH/imsample.x64.dll"
ARM64_TARGET="$ARM64_TARGET_PATH/imsample.arm64.dll"

builder_describe_outputs \
  configure    /resources/build/win/delphi_environment_generated.inc.sh \
  build:x86    /developer/src/imx/imsample/$WIN32_TARGET \
  build:x64    /developer/src/imx/imsample/$X64_TARGET \
  build:arm64  /developer/src/imx/imsample/$ARM64_TARGET
#-------------------------------------------------------------------------------------------------------------------

function do_clean_x86() {
  vs_msbuild imsample.sln //t:Clean //p:Platform=Win32
  clean_windows_project_files
}

function do_clean_x64() {
  vs_msbuild imsample.sln //t:Clean //p:Platform=x64
  clean_windows_project_files
}

function do_clean_arm64() {
  vs_msbuild imsample.sln //t:Clean //p:Platform=arm64
  clean_windows_project_files
}

function do_build_x86() {
  create-developer-output-folders
  build_version.res
  vs_msbuild imsample.sln //t:Build "//p:Platform=Win32"
  cp "$WIN32_TARGET" "$DEVELOPER_PROGRAM/imx"
  builder_if_release_build_level cp "$WIN32_TARGET_PATH/imsample.pdb" "$DEVELOPER_DEBUGPATH"
  echo "$WIN32_TARGET_PATH/imsample.pdb" "$DEVELOPER_DEBUGPATH"
}

function do_build_x64() {
  create-developer-output-folders
  build_version.res
  vs_msbuild imsample.sln //t:Build "//p:Platform=x64"
  cp "$X64_TARGET" "$DEVELOPER_PROGRAM/imx"
  builder_if_release_build_level cp "$X64_TARGET_PATH/imsample.x64.pdb" "$DEVELOPER_DEBUGPATH"
}

function do_build_arm64() {
  create-developer-output-folders
  build_version.res
  vs_msbuild imsample.sln //t:Build "//p:Platform=arm64"
  cp "$ARM64_TARGET" "$DEVELOPER_PROGRAM/imx"
  builder_if_release_build_level cp "$ARM64_TARGET_PATH/imsample.arm64.pdb" "$DEVELOPER_DEBUGPATH"
}

function do_publish_x86() {
  wrap-signcode //d "Keyman IMX Sample" "$DEVELOPER_PROGRAM/imx/imsample.dll"
  wrap-symstore "$DEVELOPER_PROGRAM/imx/imsample.dll" //t keyman-developer
  wrap-symstore "$DEVELOPER_DEBUGPATH/imsample.pdb" //t keyman-developer
}

function do_publish_x64() {
  wrap-signcode //d "Keyman IMX x64 Sample" "$DEVELOPER_PROGRAM/imx/imsample.x64.dll"
  wrap-symstore "$DEVELOPER_PROGRAM/imx/imsample.x64.dll" //t keyman-developer
  wrap-symstore "$DEVELOPER_DEBUGPATH/imsample.x64.pdb" //t keyman-developer
}

function do_publish_arm64() {
  wrap-signcode //d "Keyman IMX arm64 Sample" "$DEVELOPER_PROGRAM/imx/imsample.arm64.dll"
  wrap-symstore "$DEVELOPER_PROGRAM/imx/imsample.arm64.dll" //t keyman-developer
  wrap-symstore "$DEVELOPER_DEBUGPATH/imsample.arm64.pdb" //t keyman-developer
}

builder_run_action clean:x86        do_clean_x86
builder_run_action clean:x64            do_clean_x64
builder_run_action clean:arm64          do_clean_arm64

builder_run_action configure            configure_windows_build_environment

builder_run_action build:x86            do_build_x86
builder_run_action build:x64            do_build_x64
builder_run_action build:arm64          do_build_arm64
# builder_run_action test:project         do_test
builder_run_action publish:x86          do_publish_x86
builder_run_action publish:x64          do_publish_x64
builder_run_action publish:arm64        do_publish_arm64
