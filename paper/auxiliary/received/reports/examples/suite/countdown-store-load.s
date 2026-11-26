loop:
str r1, [r0]
ldr r2, [r0, #0]
sub r3, r3, #1
cmp r3, #0
bgt loop
