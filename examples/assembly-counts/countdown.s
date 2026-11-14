@ With r0 initially 5, address 0 executes five times.
loop:
  sub r0,r0,#1
  cmp r0,#0
  bgt loop
