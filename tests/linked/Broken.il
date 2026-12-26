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

// 継承元をたどるたびに、型引数が大きくなる
.class public auto ansi N.Pair`2<T, U> extends [System.Runtime]System.Object {}
.class interface public abstract auto ansi N.I`1<T> implements class N.I`1<class N.Pair`2<!T, !T>> {}
.class public auto ansi N.C extends [System.Runtime]System.Object implements class N.I`1<int32>
{
    .method public hidebysig static class N.C New() cil managed { ldnull ret }
    .method public hidebysig static void S() cil managed { ret }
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
