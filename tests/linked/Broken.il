// 循環している型や、.NETと同じ名前で形の違う型など、C#では作れない型
.assembly extern System.Runtime {}
.assembly extern '//server/share/Nothing' {}
.assembly 'Broken' {}

// 継承の循環
.class public auto ansi N.A extends N.B
{
    .method public hidebysig static void S() cil managed { ret }
}
.class public auto ansi N.B extends N.A {}
.class public auto ansi N.G`1<T> extends class N.G`1<class N.G`1<!T>>
{
    .method public hidebysig static void S() cil managed { ret }
}

// ない型引数を使う
.class public auto ansi N.Params extends [System.Runtime]System.Object
{
    .field public static !0 Field
    .field public static literal string Text = int32(1)
    .field public static literal int32 Number = "1"
    .method public hidebysig static void Outer<T>(!!1 x) cil managed { ret }
    .method public hidebysig static void Outer<T>(!!1 x, int32 y) cil managed { ret }
    .method public hidebysig static !3 Type() cil managed { ldnull ret }
    .method public hidebysig static class N.G`1<int32, int32> Count() cil managed { ldnull ret }
    .method public hidebysig static class N.G`1 None() cil managed { ldnull ret }
}

// 値が整数ではない`enum`
.class public auto ansi sealed N.Real extends [System.Runtime]System.Enum
{
    .field public specialname rtspecialname float32 value__
}
.class public auto ansi sealed N.Empty extends [System.Runtime]System.Enum {}

// 継承元をたどるたびに、型引数が大きくなる
.class public auto ansi N.Pair`2<T, U> extends [System.Runtime]System.Object {}
.class interface public abstract auto ansi N.I`1<T> implements class N.I`1<class N.Pair`2<!T, !T>> {}
.class public auto ansi N.C extends [System.Runtime]System.Object implements class N.I`1<int32>
{
    .method public hidebysig static class N.C New() cil managed { ldnull ret }
    .method public hidebysig static void S() cil managed { ret }
}

// 実装しているインターフェースの数が、段ごとに2倍になる
.class public auto ansi N.L`1<T> extends [System.Runtime]System.Object {}
.class public auto ansi N.R`1<T> extends [System.Runtime]System.Object {}
.class interface public abstract auto ansi N.D0`1<T> implements class N.D1`1<class N.L`1<!T>>, class N.D1`1<class N.R`1<!T>> {}
.class interface public abstract auto ansi N.D1`1<T> implements class N.D2`1<class N.L`1<!T>>, class N.D2`1<class N.R`1<!T>> {}
.class interface public abstract auto ansi N.D2`1<T> implements class N.D3`1<class N.L`1<!T>>, class N.D3`1<class N.R`1<!T>> {}
.class interface public abstract auto ansi N.D3`1<T> implements class N.D4`1<class N.L`1<!T>>, class N.D4`1<class N.R`1<!T>> {}
.class interface public abstract auto ansi N.D4`1<T> implements class N.D5`1<class N.L`1<!T>>, class N.D5`1<class N.R`1<!T>> {}
.class interface public abstract auto ansi N.D5`1<T> implements class N.D6`1<class N.L`1<!T>>, class N.D6`1<class N.R`1<!T>> {}
.class interface public abstract auto ansi N.D6`1<T> implements class N.D7`1<class N.L`1<!T>>, class N.D7`1<class N.R`1<!T>> {}
.class interface public abstract auto ansi N.D7`1<T> implements class N.D8`1<class N.L`1<!T>>, class N.D8`1<class N.R`1<!T>> {}
.class interface public abstract auto ansi N.D8`1<T> implements class N.D9`1<class N.L`1<!T>>, class N.D9`1<class N.R`1<!T>> {}
.class interface public abstract auto ansi N.D9`1<T> implements class N.D10`1<class N.L`1<!T>>, class N.D10`1<class N.R`1<!T>> {}
.class interface public abstract auto ansi N.D10`1<T> implements class N.D11`1<class N.L`1<!T>>, class N.D11`1<class N.R`1<!T>> {}
.class interface public abstract auto ansi N.D11`1<T> implements class N.D12`1<class N.L`1<!T>>, class N.D12`1<class N.R`1<!T>> {}
.class interface public abstract auto ansi N.D12`1<T> implements class N.D13`1<class N.L`1<!T>>, class N.D13`1<class N.R`1<!T>> {}
.class interface public abstract auto ansi N.D13`1<T> implements class N.D14`1<class N.L`1<!T>>, class N.D14`1<class N.R`1<!T>> {}
.class interface public abstract auto ansi N.D14`1<T> implements class N.D15`1<class N.L`1<!T>>, class N.D15`1<class N.R`1<!T>> {}
.class interface public abstract auto ansi N.D15`1<T> implements class N.D16`1<class N.L`1<!T>>, class N.D16`1<class N.R`1<!T>> {}
.class interface public abstract auto ansi N.D16`1<T> implements class N.D17`1<class N.L`1<!T>>, class N.D17`1<class N.R`1<!T>> {}
.class interface public abstract auto ansi N.D17`1<T> implements class N.D18`1<class N.L`1<!T>>, class N.D18`1<class N.R`1<!T>> {}
.class interface public abstract auto ansi N.D18`1<T> implements class N.D19`1<class N.L`1<!T>>, class N.D19`1<class N.R`1<!T>> {}
.class interface public abstract auto ansi N.D19`1<T> implements class N.D20`1<class N.L`1<!T>>, class N.D20`1<class N.R`1<!T>> {}
.class interface public abstract auto ansi N.D20`1<T> {}
.class public auto ansi N.Diamond extends [System.Runtime]System.Object implements class N.D0`1<int32>
{
    .method public hidebysig static class N.Diamond New() cil managed { ldnull ret }
}

// `Loop`を`In<Loop>`にできるかを調べるために、同じことを調べる必要がある
.class interface public abstract auto ansi N.In`2<- T, - U> {}
.class public auto ansi N.Loop`1<T> extends [System.Runtime]System.Object
    implements class N.In`2<class N.In`2<class N.Loop`1<class N.Loop`1<!T>>, class N.Loop`1<class N.Loop`1<!T>>>, class N.In`2<class N.Loop`1<class N.Loop`1<!T>>, class N.Loop`1<class N.Loop`1<!T>>>>
{
    .method public hidebysig static class N.Loop`1<!T> New() cil managed { ldnull ret }
}

// 型引数のない`List`と`Func`
.class public auto ansi System.Collections.Generic.List extends [System.Runtime]System.Object {}
.class public auto ansi System.Func extends [System.Runtime]System.Object {}
.class public auto ansi N.'It\'s \\' extends [System.Runtime]System.Object {}
.class public auto ansi N.List extends [System.Runtime]System.Object
{
    .method public hidebysig static void S() cil managed { ret }
    .method public hidebysig static class System.Collections.Generic.List list() cil managed { ldnull ret }
    .method public hidebysig static class System.Func func() cil managed { ldnull ret }
    .method public hidebysig static class N.'It\'s \\' quote() cil managed { ldnull ret }
}
