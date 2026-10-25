	.text
	.align	2
	.global	main
	.type	main, %function
main:
	mov	ip, sp
	stmfd	sp!, {fp, ip, lr, pc}
	sub	fp, ip, #4
	sub	sp, sp, #8
	mov	r0, #3
	mov	r1, #0
	b	.Loutercheck
.Louterbody:
	mov	r1, #2
	b	.Linnercheck
.Linnerbody:
	sub	r1, r1, #1
.Linnercheck:
	cmp	r1, #0
	bgt	.Linnerbody
	sub	r0, r0, #1
.Loutercheck:
	cmp	r0, #0
	bgt	.Louterbody
	mov	r0, #0
	sub	sp, fp, #12
	ldmfd	sp, {fp, sp, pc}
	.size	main, .-main
