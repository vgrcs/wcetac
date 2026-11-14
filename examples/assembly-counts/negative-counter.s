@ With r0 initially -3, address 0 executes three times.
loop:
  add r0,r0,#1
  cmp r0,#0
  blt loop
