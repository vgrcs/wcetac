	.text
	.align 2
	.global main
	.type main, %function
main:
	mov ip, sp
	stmfd sp!, {fp, ip, lr, pc}
	sub fp, ip, #4
	sub sp, sp, #4
	mov r6, #0
	mov r7, #10
	mov r8, #0
	mvn r10, #0
	cmp r10, #0
	mov sl, #77
	beq .Ltake0
	mov r0, #1
	b .Ljoin0
	.Ltake0:
	mov r0, #2
	.Ljoin0:
	mul r6, r6, r7
	add r6, r6, r0
	add r8, r8, sl
	mov r10, #0
	cmp r10, #0
	mov sl, #77
	beq .Ltake1
	mov r0, #1
	b .Ljoin1
	.Ltake1:
	mov r0, #2
	.Ljoin1:
	mul r6, r6, r7
	add r6, r6, r0
	add r8, r8, sl
	mov r10, #1
	cmp r10, #0
	mov sl, #77
	beq .Ltake2
	mov r0, #1
	b .Ljoin2
	.Ltake2:
	mov r0, #2
	.Ljoin2:
	mul r6, r6, r7
	add r6, r6, r0
	add r8, r8, sl
	sub sp, fp, #12
	ldmfd sp, {fp, sp, pc}
	.size main, .-main
