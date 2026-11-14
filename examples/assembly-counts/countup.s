@ With r0 initially 0, address 0 executes five times.
loop:
  add r0,r0,#1
  cmp r0,#5
  blt loop
