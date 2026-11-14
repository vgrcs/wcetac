@ With r0 initially 0, the instruction at address 8 is never reached.
@ Its traversal count is zero, but execution does not terminate.
loop:
  cmp r0,#0
  bge loop
  add r1,r1,#0
