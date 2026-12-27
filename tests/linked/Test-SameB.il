// もう1つの`Test-Same*.dll`にも、同じ名前の型がある
.assembly extern System.Runtime {}
.assembly 'Test-SameB' {}

.class public auto ansi beforefieldinit Same.Helper extends [System.Runtime]System.Object
{
    .method public hidebysig specialname rtspecialname instance void .ctor() cil managed
    {
        ldarg.0
        call instance void [System.Runtime]System.Object::.ctor()
        ret
    }
    .method public hidebysig instance int32 OnlyB() cil managed { ldc.i4.2 ret }
}
.class public auto ansi beforefieldinit Same.B extends [System.Runtime]System.Object
{
    .method public hidebysig static class Same.Helper Create() cil managed
    {
        newobj instance void Same.Helper::.ctor()
        ret
    }
    .method public hidebysig static int32 Take(class Same.Helper 'helper') cil managed
    {
        ldarg.0
        callvirt instance int32 Same.Helper::OnlyB()
        ret
    }
}
