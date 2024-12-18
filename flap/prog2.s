.data
z:
	/* z */
	.quad 0
y:
	/* y */
	.quad 0
x:
	/* x */
	.quad 0
k:
	/* k */
	.quad 0
.text
	.globl main
.p2align 3, 144
main:
	/* Program entry point. */
	subq $8, %rsp
	call .I_570419179
	movq $0, %rdi
	call exit
.p2align 3, 144
.I_570419179:
	/* Initializer for x, y, z, k. */
	movq $6, x()
	movq $7, y()
	movq y(), %r15
	imulq x(), %r15
	movq %r15, z()
	movq z(), %r15
	subq x(), %r15
	movq %r15, k()
