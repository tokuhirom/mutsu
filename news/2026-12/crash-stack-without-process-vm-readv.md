# Crash reports keep the caller on Linux kernels without process_vm_readv

When Linux reports that `process_vm_readv` is unavailable, mutsu now copies
the top eight stack words through a nonblocking pipe. This lets the crash
report show the return address after a jump to a bad address. An unreadable
stack still leaves the rest of the report intact (#25266).
