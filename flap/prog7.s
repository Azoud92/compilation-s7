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
	subq $16, %rsp
	pushq %rdi
	pushq %rsi
	pushq %rdx
	pushq %rcx
	pushq %r8
	pushq %r9
	movq %rdi, -8(%rbp)
	movq -8(%rbp), %r15
	cmpq $0, %r15
	je _Lend
	jmp _Lloop
_Lloop:
	movq -8(%rbp), %r15
	subq $1, %r15
	movq %r15, -16(%rbp)
	movq -16(%rbp), %rdi
	call fact
	addq $0, %rsp
	movq -8(%rbp), %r15
	imulq %rax, %r15
	movq %r15, -16(%rbp)
	movq -16(%rbp), %rax
	addq $16, %rsp
	popq %r9
	popq %r8
	popq %rcx
	popq %rdx
	popq %rsi
	popq %rdi
	popq %rbp
	ret
	ret
_Lend:
	movq $1, -16(%rbp)
	movq -16(%rbp), %rax
	addq $16, %rsp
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
	movq $5, %rdi
	call fact
	addq $0, %rsp
	movq %rax, x(%rip)
	movq x(%rip), %rdi
	call observe_int
	addq $0, %rsp
	movq $0, %rdi
	call exit
	addq $0, %rsp
