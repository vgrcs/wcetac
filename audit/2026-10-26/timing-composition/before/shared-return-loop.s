	.text
	.align 2
	.global main
	.type main, %function
main:
	mov ip, sp
	stmfd sp!, {fp, ip, lr, pc}
	sub fp, ip, #4
	sub sp, sp, #8
	mov r0, #3
	bl helper
.Lbody:
	sub r0, r0, #1
	cmp r0, #0
	bgt .Lbody
	mov r0, #0
	sub sp, fp, #12
	ldmfd sp, {fp, sp, pc}
	.size main, .-main
	.align 2
	.global helper
	.type helper, %function
helper:
	mov ip, sp
	stmfd sp!, {fp, ip, lr, pc}
	sub fp, ip, #4
	sub sp, sp, #8
	mov r1, #7
	sub sp, fp, #12
	ldmfd sp, {fp, sp, pc}
	.size helper, .-helper
