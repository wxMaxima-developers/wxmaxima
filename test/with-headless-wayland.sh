#!/bin/sh
# Runs a command (usually ctest) on a Wayland desktop without a screen.
#
#   test/with-headless-wayland.sh ctest -j 2
#
# This is what CI runs the tests on: most Linux desktops are Wayland ones now,
# and wxMaxima has had bugs there that X11 never shows (touchpad scrolling,
# window sizes, reading back what was drawn).
#
# The compositor is sway, with wlroots' headless backend. Weston's headless
# backend was tried first and is not usable: it offers no wl_seat at all,
# GTK then has no pointer device, and about 200 of the tests crashed
# (gdk_seat_get_pointer: assertion 'GDK_IS_SEAT (seat)' failed). sway always
# has a seat, even with no input devices.
#
# Every window floats: sway is a tiling compositor and would otherwise give
# each test's frame the whole screen instead of the size the test asked for
# (test_PasteScroll checks a cell is taller than its 400-pixel window).
#
# No Xwayland is started, and DISPLAY is unset, so nothing can quietly fall
# back to X11. run_headless.sh, through which the unit tests start, sees
# WXM_TEST_DISPLAY=wayland and uses this compositor instead of Xvfb.
set -eu

if ! command -v sway >/dev/null 2>&1; then
    echo "with-headless-wayland.sh: sway is not installed" >&2
    exit 2
fi

runtime=$(mktemp -d "${TMPDIR:-/tmp}/wxmaxima-wayland-XXXXXX")
chmod 700 "$runtime"
cat > "$runtime/sway.cfg" <<'EOF'
output HEADLESS-1 resolution 1280x1024
for_window [app_id=".*"] floating enable
for_window [title=".*"] floating enable
xwayland disable
EOF

XDG_RUNTIME_DIR="$runtime" WLR_BACKENDS=headless WLR_RENDERER=pixman \
    WLR_LIBINPUT_NO_DEVICES=1 \
    sway -c "$runtime/sway.cfg" > "$runtime/sway.log" 2>&1 &
sway_pid=$!
trap 'kill "$sway_pid" 2>/dev/null; wait "$sway_pid" 2>/dev/null; rm -rf "$runtime"' EXIT INT TERM HUP

socket=""
for _ in $(seq 1 100); do
    for s in "$runtime"/wayland-*; do
        case "$s" in *.lock) continue ;; esac
        if [ -S "$s" ]; then socket=$s; break 2; fi
    done
    if ! kill -0 "$sway_pid" 2>/dev/null; then break; fi
    sleep 0.1
done
if [ -z "$socket" ]; then
    echo "with-headless-wayland.sh: sway did not start:" >&2
    cat "$runtime/sway.log" >&2
    exit 2
fi

# An absolute WAYLAND_DISPLAY works whatever XDG_RUNTIME_DIR the command
# uses (run_headless.sh gives every test a fresh one).
export XDG_RUNTIME_DIR="$runtime"
export WAYLAND_DISPLAY="$socket"
export GDK_BACKEND=wayland
export WXM_TEST_DISPLAY=wayland
# On Wayland GTK reads its settings through GSettings, which on a desktop is
# dconf (on X11 they come from XSETTINGS instead). dconf's worker thread and
# GLib's thread pool share a lazily created GRWLock whose atomic publication
# TSan can't see, so every GUI test in the thread-sanitizer job reported a
# "race" in g_rw_lock_reader_lock (first CI run, 2026-12-29). The in-memory
# backend starts no dconf thread, and it keeps the tests from reading
# whatever settings the user running them has stored.
export GSETTINGS_BACKEND=memory
unset DISPLAY

# Not exec: the trap has to stop sway once the command is done.
status=0
"$@" || status=$?
exit "$status"
