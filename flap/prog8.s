.data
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
	subq $56, %rsp
	pushq %rdi
	pushq %rsi
	pushq %rdx
	pushq %rcx
	pushq %r8
	pushq %r9
	movq %rdi, -8(%rbp)
	movq %rsi, -16(%rbp)
	movq %rdx, -24(%rbp)
	movq %rcx, -32(%rbp)
	movq %r8, -40(%rbp)
	movq %r9, -48(%rbp)
	movq -8(%rbp), %r15
	addq -16(%rbp), %r15
	movq %r15, -56(%rbp)
	movq -56(%rbp), %r15
	addq -24(%rbp), %r15
	movq %r15, -56(%rbp)
	movq -56(%rbp), %r15
	addq -32(%rbp), %r15
	movq %r15, -56(%rbp)
	movq -56(%rbp), %r15
	addq -40(%rbp), %r15
	movq %r15, -56(%rbp)
	movq -56(%rbp), %r15
	addq -48(%rbp), %r15
	movq %r15, -56(%rbp)
	movq -56(%rbp), %r15
	addq 16(%rbp), %r15
	movq %r15, -56(%rbp)
	movq -56(%rbp), %r15
	addq 24(%rbp), %r15
	movq %r15, -56(%rbp)
	movq -56(%rbp), %rax
	addq $56, %rsp
	popq %r9
	popq %r8
	popq %rcx
	popq %rdx
	popq %rsi
	popq %rdi
	popq %rbp
	ret
	ret
.p2align 3, 144
.I_154575915:
	/* Initializer for x. */
	pushq %rbp
	movq %rsp, %rbp
	subq $0, %rsp
	pushq %rdi
	pushq %rsi
	pushq %rdx
	pushq %rcx
	pushq %r8
	pushq %r9
	movq $1, %rdi
	movq $2, %rsi
	movq $3, %rdx
	movq $4, %rcx
	movq $5, %r8
	movq $6, %r9
	pushq $8
	pushq $7
	call add_eight_int_retrolix
	addq $16, %rsp
	movq %rax, %rdi
	call observe_int
	addq $0, %rsp
	movq $0, %rdi
	call exit
	addq $0, %rsp
