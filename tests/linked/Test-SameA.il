// もう1つの`Test-Same*.dll`にも、同じ名前の型がある
.assembly extern System.Runtime {}
.assembly 'Test-SameA' {}

.class public auto ansi beforefieldinit Same.Helper extends [System.Runtime]System.Object
{
    .method public hidebysig specialname rtspecialname instance void .ctor() cil managed
    {
        ldarg.0
        call instance void [System.Runtime]System.Object::.ctor()
        ret
    }
    .method public hidebysig instance int32 OnlyA() cil managed { ldc.i4.1 ret }
}
.class public auto ansi beforefieldinit Same.A extends [System.Runtime]System.Object
{
    .method public hidebysig static class Same.Helper Create() cil managed
    {
        newobj instance void Same.Helper::.ctor()
        ret
    }
    .method public hidebysig static int32 Take(class Same.Helper 'helper') cil managed
    {
        ldarg.0
        callvirt instance int32 Same.Helper::OnlyA()
        ret
    }
}

// 名前空間と同じ名前の型
.class public auto ansi beforefieldinit Same.Same extends [System.Runtime]System.Object
{
    .method public hidebysig static int32 One() cil managed { ldc.i4.1 ret }
}

// .NETのライブラリと同じ名前の型
.class public auto ansi beforefieldinit System.Random extends [System.Runtime]System.Object
{
    .method public hidebysig static class System.Random Create() cil managed { ldnull ret }
    .method public hidebysig instance int32 Next(string x) cil managed { ldc.i4.3 ret }
}
