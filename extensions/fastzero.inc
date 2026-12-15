{$IF DEFINED(FPC) AND DEFINED(CPUX86_64)}
procedure ZeroMem(var x; Count: SizeInt); assembler; nostackframe;
asm
{$ifndef win64}
    movq    %rdi, %rcx                // into the Win64 registers: rcx = x, rdx = Count
    movq    %rsi, %rdx
{$endif}
    xorl    %eax, %eax
    cmpq    $16, %rdx
    jl      .Lless16                  // signed: Count <= 0 goes here too
    pxor    %xmm0, %xmm0
    cmpq    $32, %rdx                 // the flags are kept for the jbe below
    leaq    -16(%rcx,%rdx), %rdx      // rdx = the last 16 bytes
    movdqu  %xmm0, (%rcx)             // the first 16 and the last 16, unaligned
    movdqu  %xmm0, (%rdx)
    jbe     .Lquit                    // 16..32: done
    movdqu  %xmm0, -16(%rdx)          // over 32: the last 32
    subq    $16, %rdx                 // rdx = the last 32 bytes
    addq    $16, %rcx
    andq    $-16, %rcx                // the first aligned address the first 16 reached
    jmp     .Lloop32test
.Lloop32:
    movdqa  %xmm0, (%rcx)             // aligned 32-byte blocks between them: no store splits a cache line
    movdqa  %xmm0, 16(%rcx)
    addq    $32, %rcx
.Lloop32test:
    cmpq    %rdx, %rcx
    jb      .Lloop32
    ret
.Lless16:
    cmpq    $8, %rdx
    jl      .Lless8
    movq    %rax, (%rcx)              // 8..15: first 8, last 8
    movq    %rax, -8(%rcx,%rdx)
    ret
.Lless8:
    cmpq    $4, %rdx
    jl      .Lless4
    movl    %eax, (%rcx)              // 4..7: first 4, last 4
    movl    %eax, -4(%rcx,%rdx)
    ret
.Lless4:
    cmpq    $1, %rdx
    jl      .Lquit                    // Count <= 0
    movb    %al, (%rcx)
    je      .Lquit                    // Count = 1 (mov keeps the flags)
    movw    %ax, -2(%rcx,%rdx)        // 2..3: first byte, last 2
.Lquit:
end;

procedure MoveAndZeroMem(var Src; var Dest; Count: SizeInt); assembler; nostackframe;
asm
{$ifndef win64}
    movq    %rdx, %r8                 // into the Win64 registers: rcx = Src, rdx = Dest, r8 = Count
    movq    %rsi, %rdx
    movq    %rdi, %rcx
{$endif}
    cmpq    $8, %r8
    jl      .Lless8                   // signed: Count <= 0 goes here too
    xorl    %r11d, %r11d
    subq    %rcx, %rdx                // rdx = Dest - Src, so one pointer walks both
    leaq    -8(%rcx,%r8), %r9         // r9 = Src's last 8 bytes, loaded before the loop can zero them
    movq    (%r9), %r10
.Lloop8:
    movq    (%rcx), %rax
    movq    %rax, (%rcx,%rdx)
    movq    %r11, (%rcx)
    addq    $8, %rcx
    cmpq    %r9, %rcx
    jb      .Lloop8
    movq    %r10, (%r9,%rdx)
    movq    %r11, (%r9)
    ret
.Lless8:
    cmpq    $4, %r8
    jl      .Lless4
    movl    (%rcx), %eax              // 4..7: first 4, last 4
    movl    -4(%rcx,%r8), %r9d
    movl    %eax, (%rdx)
    movl    %r9d, -4(%rdx,%r8)
    xorl    %eax, %eax
    movl    %eax, (%rcx)
    movl    %eax, -4(%rcx,%r8)
    ret
.Lless4:
    cmpq    $1, %r8
    jl      .Lquit                    // Count <= 0
    movzbl  (%rcx), %eax
    je      .Lone                     // Count = 1 (mov keeps the flags)
    movzwl  -2(%rcx,%r8), %r9d        // 2..3: first byte, last 2
    movb    %al, (%rdx)
    movw    %r9w, -2(%rdx,%r8)
    movb    $0, (%rcx)
    movw    $0, -2(%rcx,%r8)
    ret
.Lone:
    movb    %al, (%rdx)
    movb    $0, (%rcx)
.Lquit:
end;
{$ELSE}
procedure ZeroMem(var x; Count: SizeInt); {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  FillChar(x, Count, 0);
end;

procedure MoveAndZeroMem(var Src; var Dest; Count: SizeInt); {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  Move(Src, Dest, Count);
  FillChar(Src, Count, 0);
end;
{$IFEND}
