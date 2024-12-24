.data
x:
	/* x */
	.quad 0
.text
	.globl main
.p2align 3, 144
main:
	/* Program entry point. */
	subq $8, %rsp
	call .I_154575915
	movq $0, %rdi
	call exit
.p2align 3, 144
add_eight_int_retrolix:
	/* Retrolix function add_eight_int_retrolix. */
	pushq %rbp
	movq %rsp, %rbp
	subq $8, %rsp
	movq %rdi, 16(%rbp)
	movq %rsi, 24(%rbp)
	movq %rdx, 32(%rbp)
	movq %rcx, 40(%rbp)
	movq %r8, 48(%rbp)
	movq %r9, 56(%rbp)
	movq 16(%rbp), %r15
	addq 24(%rbp), %r15
	movq %r15, -8(%rbp)
	movq -8(%rbp), %r15
	addq 32(%rbp), %r15
	movq %r15, -8(%rbp)
	movq -8(%rbp), %r15
	addq 40(%rbp), %r15
	movq %r15, -8(%rbp)
	movq -8(%rbp), %r15
	addq 48(%rbp), %r15
	movq %r15, -8(%rbp)
	movq -8(%rbp), %r15
	addq 56(%rbp), %r15
	movq %r15, -8(%rbp)
	movq -8(%rbp), %r15
	addq 64(%rbp), %r15
	movq %r15, -8(%rbp)
	movq -8(%rbp), %r15
	addq 72(%rbp), %r15
	movq %r15, -8(%rbp)
	movq -8(%rbp), %rax
	addq $8, %rsp
	popq %rbp
	ret
	ret
.p2align 3, 144
.I_154575915:
	/* Initializer for x. */
	pushq %rbp
	movq %rsp, %rbp
	subq $0, %rsp
	movq $1, %rdi
	movq $2, %rsi
	movq $3, %rdx
	movq $4, %rcx
	movq $5, %r8
	movq $6, %r9
	pushq $7
	pushq $8
	call add_eight_int_retrolix
	addq $16, %rsp
	movq %rax, x(%rip)
	movq x(%rip), %rdi
	call observe_int
