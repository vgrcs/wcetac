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
	mov	r2, #0
	b	.Lcheck
.Lbody:
	cmp	r1, #2
	bgt	.Lhigh
	mov	r2, #0
	b	.Ljoin
.Lhigh:
	mov	r2, #1
.Ljoin:
	sub	r1, r1, #1
	cmp	r1, #0
	moveq	r0, #0
.Lcheck:
	cmp	r0, #0
	bgt	.Lbody
	mov	r0, r2
	sub	sp, fp, #12
	ldmfd	sp, {fp, sp, pc}
	.size	main, .-main
