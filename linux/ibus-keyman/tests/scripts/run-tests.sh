#!/usr/bin/env bash
# shellcheck disable=SC2312

set -eu

TOP_SRCDIR=${top_srcdir:-$(realpath "$(dirname "$0")/../..")}
TESTBASEDIR=${XDG_DATA_HOME:-${HOME}/.local/share}/keyman
TESTDIR=${TESTBASEDIR}/test_kmx
CLEANUP_FILE=/tmp/ibus-keyman-test-cleanup
PID_FILE=/tmp/ibus-keyman-test.pids
ENV_FILE=/tmp/keyman-env.txt

. "$(dirname "$0")"/test-helper.inc.sh

local_cleanup() {
  cleanup "${CLEANUP_FILE}" "${DISPLAY_SERVER:-}"
}

if [[ -v KEYMAN_PKG_BUILD ]]; then
  # During package builds we skip these tests that require to start ibus because
  # ibus requires to find /var/lib/dbus/machine-id or /etc/machine-id, otherwise it fails with:
  # "Bail out! IBUS-FATAL-WARNING: Unable to load /var/lib/dbus/machine-id: Failed to open file
  # “/var/lib/dbus/machine-id”: No such file or directory"
  echo "1..0 # SKIP on package build"
  exit 0
fi

if ! command -v Xvfb > /dev/null || ! command -v Xephyr > /dev/null || ! command -v metacity > /dev/null || ! command -v mutter > /dev/null; then
  echo "Please install Xvfb, Xephyr, metacity and mutter before running these tests!"
  echo "sudo apt install xvfb xserver-xephyr metacity mutter"
  exit 1
fi

function help() {
  echo "Usage:"
  echo "  $0 [-k] [--tap] [--surrounding-text] [--no-surrounding-text] [--no-wayland] [--no-x11] [-- [TEST...]]"
  echo
  echo "Arguments:"
  echo "  --help, -h, -?          Display this help"
  echo "  --verbose, -v           Run tests verbosely"
  echo "  --debug                 debug test logging output"
  echo "  --remote-debug          start gdbserver after setup but prior to running the tests"
  echo "  -k                      passed to GLib testing framework"
  echo "  --tap                   output in TAP format. Passed to GLib testing framework"
  echo "  --surrounding-text      run tests with surrounding texts enabled"
  echo "  --no-surrounding-text   run tests without support for surrounding text"
  echo "  --no-wayland            don't run tests with Wayland"
  echo "  --no-x11                don't run tests with X11"
  echo
  echo "If no TESTs are specified then all tests are run."
  echo "If neither --surrounding-text nor --no-surrounding-text are specified then the tests run with both settings."
  exit 0
}

function run_tests() {
  DISPLAY_SERVER=$1
  shift

  if [[ -d "$(dirname "$0")/../../../build/$(arch)/debug" ]]; then
    CONFIG=debug
  elif [[ -d "$(dirname "$0")/../../../build/$(arch)/release" ]]; then
    CONFIG=release
  else
    echo "Cannot find ../../../build/$(arch)/debug or ../../../build/$(arch)/release"
    exit 9
  fi

  G_TEST_BUILDDIR="$(dirname "$0")/../../../build/$(arch)/${CONFIG}/tests"

  setup "${DISPLAY_SERVER}" "${ENV_FILE}" "${CLEANUP_FILE}" "${PID_FILE}" --standalone

  if [[ "${DOCKER_RUNNING:-false}" == "true" ]]; then
    echo "# NOTE: When the tests fail check ibus-engine-keyman.log, ibus-daemon.log and km-test-server.log in build/docker-linux/tmp/!"
  else
    echo "# NOTE: When the tests fail check /tmp/ibus-engine-keyman.log, /tmp/ibus-daemon.log and /tmp/km-test-server.log!"
  fi
  echo ""

  if [[ $# -gt 0 ]]; then
    TESTFILES=("$@")
  else
    pushd "${TESTDIR}" > /dev/null || exit
    TESTFILES=(*.kmx)
    popd > /dev/null || exit
  fi

  echo "# Starting tests..."
  # shellcheck disable=SC1090
  source "${ENV_FILE}"
  # shellcheck disable=SC2154
  echo "DBUS_SESSION_BUS_ADDRESS=${DBUS_SESSION_BUS_ADDRESS}"

  if [[ -n ${REMOTE_DEBUG:-} ]]; then
    echo "===> Now attach debugger to ${REMOTE_HOST}"
  fi

  # Note: -k and --tap are consumed by the GLib testing framework
  TEST_ARGS=()
  [[ -n "${ARG_K:-}" ]] && TEST_ARGS+=("${ARG_K}")
  [[ -n "${ARG_TAP:-}" ]] && TEST_ARGS+=("${ARG_TAP}")
  [[ -n "${ARG_VERBOSE:-}" ]] && TEST_ARGS+=("${ARG_VERBOSE}")
  [[ -n "${ARG_DEBUG:-}" ]] && TEST_ARGS+=("${ARG_DEBUG}")
  [[ -n "${ARG_SURROUNDING_TEXT:-}" ]] && TEST_ARGS+=("${ARG_SURROUNDING_TEXT}")
  [[ -n "${ARG_NO_SURROUNDING_TEXT:-}" ]] && TEST_ARGS+=("${ARG_NO_SURROUNDING_TEXT}")
  ${REMOTE_DEBUG:-} "${G_TEST_BUILDDIR:-../../build/$(arch)/${CONFIG}/tests}/ibus-keyman-tests" "${TEST_ARGS[@]}" \
    --directory "${TESTDIR}" "${DISPLAY_SERVER}" "${TESTFILES[@]}" || true
  echo "# Finished tests."

  cleanup "${CLEANUP_FILE}" "${DISPLAY_SERVER:-}"
}

USE_WAYLAND=1
USE_X11=1
ALL_ARGS=("$@")

while (( $# )); do
  case $1 in
    --help|-h|-\?) help ;;
    -k) ARG_K=$1 ;;
    --tap) ARG_TAP=$1 ;;
    --surrounding-text) ARG_SURROUNDING_TEXT=$1 ;;
    --no-surrounding-text) ARG_NO_SURROUNDING_TEXT=$1 ;;
    --no-wayland) USE_WAYLAND=0;;
    --no-x11) USE_X11=0;;
    --verbose|-v) ARG_VERBOSE=--verbose;;
    --debug) ARG_DEBUG=--debug-log;;
    --remote-debug)
      if [[ -z "${DOCKER_RUNNING:-}" ]]; then
        REMOTE_HOST="$(ip route get 8.8.8.8 | sed -E 's/.*src (\S+) .*/\1/;t;d'):2345"
      else
        REMOTE_HOST="localhost:2345"
        if ! dpkg -l gdbserver &> /dev/null; then
          echo "Installing gdbserver..."
          sudo apt update && sudo apt install -y gdbserver
        fi
      fi
      REMOTE_DEBUG="gdbserver ${REMOTE_HOST}"
      ;;
    --) shift; break ;;
    *) echo "Error: Unexpected argument \"$1\". Exiting." ; exit 4 ;;
  esac
  shift
done

if ! can_run_wayland && [[ "${USE_WAYLAND}" == "1" ]]; then
  # support for --headless got added in mutter 40.x
  echo "# WARNING: mutter doesn't support running headless. Skipping Wayland tests."
  USE_WAYLAND=0
  if [[ "${USE_X11}" == "0" ]]; then
    echo "ERROR: no tests to run. Can't run Wayland tests, and --no-x11 is specified."
    exit 8
  fi
fi

if [[ "${USE_WAYLAND}" == "0" ]] && [[ "${USE_X11}" == "0" ]]; then
  echo "ERROR: I'll have to run somewhere. Specifying both --no-wayland and --no-x11 is not allowed."
  exit 6
fi

G_TEST_BUILDDIR="${G_TEST_BUILDDIR:-../../build/$(arch)/debug/tests}"
if [[ ! -f "${G_TEST_BUILDDIR}/ibus-keyman-tests" ]]; then
  G_TEST_BUILDDIR="${G_TEST_BUILDDIR:-../../build/$(arch)/release/tests}"
fi

if [[ "${USE_WAYLAND}" == "1" ]] && [[ "${USE_X11}" == "1" ]]; then
  if [[ -z "${REMOTE_DEBUG:-}" ]]
  then
    # Restart script to first run Wayland tests
    "$0" --no-x11 "${ALL_ARGS[@]}"
    # and now X11 tests
    "$0" --no-wayland "${ALL_ARGS[@]}"
    exit 0
  else
    echo "# Wayland and X11 cannot be run simultaneously with remote debugging. Please choose only one of them, use --no-wayland or --no-x11."
    exit 7
  fi
fi

echo > "${CLEANUP_FILE}"
echo > "${PID_FILE}"
trap local_cleanup EXIT SIGINT

if [[ "${USE_WAYLAND}" == "1" ]]; then
  run_tests --wayland "$@"
fi

if [[ "${USE_X11}" == "1" ]]; then
  run_tests --x11 "$@"
fi
