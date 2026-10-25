	.text
	.align	2
	.global	main
	.type	main, %function
main:
	mov	ip, sp
	stmfd	sp!, {fp, ip, lr, pc}
	sub	fp, ip, #4
	sub	sp, sp, #8
	mov	r0, #1
	mov	r1, #5
	str	r1, [fp, #-16]
	mov	r1, #0
	b	.Lcheck
.Lbody:
	ldr	r1, [fp, #-16]
	sub	r1, r1, #1
	str	r1, [fp, #-16]
	cmp	r1, #0
	moveq	r0, #0
	mov	r1, #0
.Lcheck:
	cmp	r0, #0
	bgt	.Lbody
	mov	r0, #0
	sub	sp, fp, #12
	ldmfd	sp, {fp, sp, pc}
	.size	main, .-main
