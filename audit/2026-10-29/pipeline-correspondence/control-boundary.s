	.text
	.align 2
	.global main
	.type main, %function
main:
	mov ip, sp
	stmfd sp!, {fp, ip, lr, pc}
	sub fp, ip, #4
	sub sp, sp, #4
	mov r0, #1
	cmp r0, #0
	beq .Lzero
	mov r1, #7
	b .Lend
.Lzero:
	mov r1, #9
.Lend:
	sub sp, fp, #12
	ldmfd sp, {fp, sp, pc}
	.size main, .-main
