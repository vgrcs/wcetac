.text
main:
mov ip, sp
stmfd sp!, {fp, ip, lr, pc}
sub fp, ip, #4
ldr r0, pool
ldr r1, [r0]
sub sp, fp, #12
ldmfd sp, {fp, sp, pc}
pool:
.word missing
.data
.align 2
object:
.short 1, 2
