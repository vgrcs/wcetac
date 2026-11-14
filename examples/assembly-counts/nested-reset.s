@ r0 is the remaining outer count; r2 supplies zero for the reset.
@ With r0=3, r1=0, r2=0, address 4 executes 3*5=15 times.
@ ADD with a constant source is used because MOV is outside this subset.
outer:
  add r1,r2,#5
inner:
  sub r1,r1,#1
  cmp r1,#0
  bgt inner
  sub r0,r0,#1
  cmp r0,#0
  bgt outer
