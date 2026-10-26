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
	mov r3, #1
	mov r3, #2
	mov r3, #3
	mov r3, #4
	mov r3, #5
	mov r3, #6
	mov r3, #7
	mov r3, #8
	mov r3, #9
	mov r3, #10
	mov r3, #11
	mov r3, #12
	mov r3, #13
	mov r3, #14
	mov r3, #15
	mov r3, #16
	mov r3, #17
	mov r3, #18
	mov r3, #19
	mov r3, #20
	mov r3, #21
	mov r3, #22
	mov r3, #23
	mov r3, #24
	mov r3, #25
	mov r3, #26
	mov r3, #27
	mov r3, #28
	mov r3, #29
	mov r3, #30
	mov r3, #31
	mov r3, #32
	mov r3, #33
	mov r3, #34
	mov r3, #35
	mov r3, #36
	mov r3, #37
	mov r3, #38
	mov r3, #39
	mov r3, #40
	mov r3, #41
	mov r3, #42
	mov r3, #43
	mov r3, #44
	mov r3, #45
	mov r3, #46
	mov r3, #47
	mov r3, #48
	mov r3, #49
	mov r3, #50
	mov r3, #51
	mov r3, #52
	mov r3, #53
	mov r3, #54
	mov r3, #55
	mov r3, #56
	mov r3, #57
	mov r3, #58
	mov r3, #59
	mov r3, #60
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
