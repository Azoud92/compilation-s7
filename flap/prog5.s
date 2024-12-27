.data
.text
	.globl main
.p2align 3, 144
main:
	/* Program entry point. */
	subq $8, %rsp
	call .I_129913994
	movq $0, %rdi
	call exit
.p2align 3, 144
.I_129913994:
	/* Initializer for . */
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
	call add_eight_int
	addq $16, %rsp
	movq %rax, %rdi
	call observe_int
	addq $0, %rsp
	movq $0, %rdi
	call exit
	addq $0, %rsp
