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
fact:
	/* Retrolix function fact. */
	pushq %rbp
	movq %rsp, %rbp
	subq $8, %rsp
	movq %rdi, 16(%rbp)
	movq 16(%rbp), %r15
	cmpq $0, %r15
	je _Lend
	jmp _Lloop
_Lloop:
	movq 16(%rbp), %r15
	subq $1, %r15
	movq %r15, -8(%rbp)
	subq $8, %rsp
	movq -8(%rbp), %rdi
	call fact
	addq $8, %rsp
	movq 16(%rbp), %r15
	imulq %rax, %r15
	movq %r15, -8(%rbp)
	movq -8(%rbp), %rax
	addq $8, %rsp
	popq %rbp
	ret
	ret
_Lend:
	movq $1, -8(%rbp)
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
	movq $5, %rdi
	call fact
	movq %rax, x(%rip)
	movq x(%rip), %rdi
	call observe_int
