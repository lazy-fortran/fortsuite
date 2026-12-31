#!/bin/sh
# Runs the program behind it with at most 16 GB of memory and files of 100 MB. macOS has no limit for the memory.
ulimit -c 0
ulimit -f 200000
ulimit -v 16000000 2> /dev/null || :
exec "$@"
