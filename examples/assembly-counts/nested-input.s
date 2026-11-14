@ r0 is the outer count, r2 is the unchanged positive input inner limit.
@ r1 is initially unknown and reset from r2 on each outer iteration.
@ For r0 in [1,3] and r2 in [1,5], address 4 executes at most 15 times.
outer:
  add r1,r2,#0
inner:
  sub r1,r1,#1
  cmp r1,#0
  bgt inner
  sub r0,r0,#1
  cmp r0,#0
  bgt outer
