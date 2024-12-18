.data
res:
	/* res */
	.quad 0
.text
	.globl main
.p2align 3, 144
main:
	/* Program entry point. */
	subq $8, %rsp
	call .I_1058901101
	movq $0, %rdi
	call exit
.p2align 3, 144
.I_1058901101:
	/* Initializer for res. */
	movq $5, %r15
	imulq $4, %r15
	movq %r15, v1()
	/*  v1 = 5 * 4 */
	movq v1(), %r15
	imulq $3, %r15
	movq %r15, v2()
	/*  v2 = v1 * 3 */
	movq v2(), %r15
	imulq $2, %r15
	movq %r15, res()
	/*  res = v2 * 2 = 120 */
