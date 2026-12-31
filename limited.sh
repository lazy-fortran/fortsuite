#!/bin/sh
# Runs the program behind it with at most 16 GB of memory and files of BLOCKS*512 bytes, 100 MB unless it is given. macOS has no limit for the memory.
ulimit -c 0
ulimit -f "${BLOCKS:-200000}"
ulimit -v 16000000 2> /dev/null || :
exec "$@"
