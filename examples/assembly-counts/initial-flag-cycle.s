@ The unknown initial zero flag includes true, which loops forever.
loop:
  beq loop
  add r0,r0,#0
