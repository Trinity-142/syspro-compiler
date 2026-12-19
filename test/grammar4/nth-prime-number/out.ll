; ModuleID = 'spl'
source_filename = "spl"
target datalayout = "e-m:e-p270:32:32-p271:32:32-p272:64:64-i64:64-i128:128-f80:128-n8:16:32:64-S128"
target triple = "x86_64-unknown-linux-gnu"

declare void @println_int(i64)

define i1 @is_prime(i64 %num) {
entry:
  %num.1 = alloca i64, align 8
  store i64 %num, ptr %num.1, align 8
  %num.2 = load i64, ptr %num.1, align 8
  %eqtmp.3 = icmp eq i64 %num.2, 2
  br i1 %eqtmp.3, label %if.then.1, label %if.end.2
if.then.1:
  ret i1 true
if.end.2:
  %num.4 = load i64, ptr %num.1, align 8
  %slttmp.5 = icmp slt i64 %num.4, 2
  br i1 %slttmp.5, label %or.end.4, label %or.rhs.3
or.rhs.3:
  %num.6 = load i64, ptr %num.1, align 8
  %srem.7 = srem i64 %num.6, 2
  %eqtmp.8 = icmp eq i64 %srem.7, 0
  br label %or.end.4
or.end.4:
  %ortmp.9 = phi i1 [ true, %if.end.2 ], [ %eqtmp.8, %or.rhs.3 ]
  br i1 %ortmp.9, label %if.then.5, label %if.end.6
if.then.5:
  ret i1 false
if.end.6:
  %i.10 = alloca i64, align 8
  store i64 3, ptr %i.10, align 8
  br label %while.cond.7
while.cond.7:
  %i.11 = load i64, ptr %i.10, align 8
  %i.12 = load i64, ptr %i.10, align 8
  %mul.13 = mul i64 %i.11, %i.12
  %num.14 = load i64, ptr %num.1, align 8
  %sletmp.15 = icmp sle i64 %mul.13, %num.14
  br i1 %sletmp.15, label %while.body.8, label %while.end.9
while.body.8:
  %num.16 = load i64, ptr %num.1, align 8
  %i.17 = load i64, ptr %i.10, align 8
  %srem.18 = srem i64 %num.16, %i.17
  %eqtmp.19 = icmp eq i64 %srem.18, 0
  br i1 %eqtmp.19, label %if.then.10, label %if.end.11
if.then.10:
  ret i1 false
if.end.11:
  %i.20 = load i64, ptr %i.10, align 8
  %add.21 = add i64 %i.20, 2
  store i64 %add.21, ptr %i.10, align 8
  br label %while.cond.7
while.end.9:
  ret i1 true
}

define i64 @nth_prime(i64 %n) {
entry:
  %n.1 = alloca i64, align 8
  store i64 %n, ptr %n.1, align 8
  %n.2 = load i64, ptr %n.1, align 8
  %slttmp.3 = icmp slt i64 %n.2, 1
  br i1 %slttmp.3, label %if.then.1, label %if.end.2
if.then.1:
  ret i64 -1
if.end.2:
  %k.4 = alloca i64, align 8
  store i64 0, ptr %k.4, align 8
  %ans.5 = alloca i64, align 8
  store i64 1, ptr %ans.5, align 8
  br label %while.cond.3
while.cond.3:
  %k.6 = load i64, ptr %k.4, align 8
  %n.7 = load i64, ptr %n.1, align 8
  %slttmp.8 = icmp slt i64 %k.6, %n.7
  br i1 %slttmp.8, label %while.body.4, label %while.end.5
while.body.4:
  %ans.9 = load i64, ptr %ans.5, align 8
  %add.10 = add i64 %ans.9, 1
  store i64 %add.10, ptr %ans.5, align 8
  %ans.11 = load i64, ptr %ans.5, align 8
  %call.is_prime.12 = call i1 @is_prime(i64 %ans.11)
  br i1 %call.is_prime.12, label %if.then.6, label %if.end.7
if.then.6:
  %k.13 = load i64, ptr %k.4, align 8
  %add.14 = add i64 %k.13, 1
  store i64 %add.14, ptr %k.4, align 8
  br label %if.end.7
if.end.7:
  br label %while.cond.3
while.end.5:
  %ans.15 = load i64, ptr %ans.5, align 8
  ret i64 %ans.15
}

define i64 @main() {
entry:
  %n.1 = alloca i64, align 8
  store i64 42, ptr %n.1, align 8
  %n.2 = load i64, ptr %n.1, align 8
  %call.nth_prime.3 = call i64 @nth_prime(i64 %n.2)
  %p.4 = alloca i64, align 8
  store i64 %call.nth_prime.3, ptr %p.4, align 8
  %p.5 = load i64, ptr %p.4, align 8
  call void @println_int(i64 %p.5)
  ret i64 0
}
