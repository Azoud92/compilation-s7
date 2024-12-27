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
	pushq %rbp
	movq %rsp, %rbp
	subq $24, %rsp
	pushq %rdi
	pushq %rsi
	pushq %rdx
	pushq %rcx
	pushq %r8
	pushq %r9
	movq $5, %r15
	imulq $4, %r15
	movq %r15, -8(%rbp)
	/*  v1 = 5 * 4 */
	movq -8(%rbp), %r15
	imulq $3, %r15
	movq %r15, -16(%rbp)
	/*  v2 = v1 * 3 */
	movq -16(%rbp), %r15
	imulq $2, %r15
	movq %r15, res(%rip)
	/*  res = v2 * 2 = 120 */
	movq $0, %rdi
	subq $8, %rsp
	call exit
	addq $8, %rsp
