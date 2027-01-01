# Two faults of GHC's runtime, each in a small program

Kept to check a compiler before moving to it (`specs/ghc-upgrade.md`). Outside every build; they need only GHC and its own packages.

```sh
cd experiments/ghc-runtime-faults
python3 lost_wakeup.py 3000 > LostWakeup.hs
ghc -O1 -threaded -rtsopts -outputdir o1 LostWakeup.hs && ./LostWakeup +RTS -N4     # a few runs; needs 4 cores
ghc -O1 -threaded -package unix -outputdir o2 ClosedFd.hs && ./ClosedFd
```

Both exit with 1 when they meet their fault, and with 0 when not.

- **`lost_wakeup.py`: GHC #26324.** Three threads use the same string literal for the first time at once. One unpacks it, two wait. If the first has to be given more stack
  just then, and is stopped once more before it is done, the runtime forgets the two. They wait for ever for a string that is there. The program uses each literal under a
  different number of stack frames, because only some 16 depths of 100 fill the stack at the right place. It may miss the fault in a run: run it several times.
  Seen on 2027-01-01, 4 CPUs: 32 of 50 runs hung with 9.10.3; none of 200 with 9.12.5, none of 200 with 9.14.2. Some of the forgotten threads die with `<<loop>>` instead of waiting:
  the garbage collector finds them, and takes them for a loop.
- **`ClosedFd.hs`: GHC #21969.** A thread waits on a file descriptor that is already closed and gets an error. After that, in the faulty versions, closing the next descriptor with the same number fails, and
  any wait on a descriptor whose number is 32 further never ends. It needs no luck. 9.10.3 and 9.12.5 have it, 9.14.2 doesn't.
