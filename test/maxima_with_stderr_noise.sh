#!/bin/sh
# Stands in for Maxima in the corrupt_wxmx_smoke_stderr_noise test (GH #2727):
# writes one line to stderr, as some Maxima builds do while they start up (a
# help system that can't find its index, an SBCL style warning, ...), and then
# hands over to the real Maxima named by $REAL_MAXIMA.
#
# wxMaxima counts any such line as an error, and an error used to drop a
# --batch run whose file had failed to open into interactive use, so it never
# exited. Our own CI's Maxima prints nothing there, which is why only Debian
# Sid saw the hang.
echo "Warning: simulated startup message on stderr (wxMaxima test)" >&2
exec "$REAL_MAXIMA" "$@"
