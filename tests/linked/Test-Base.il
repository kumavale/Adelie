.assembly extern System.Runtime {}
.assembly 'Test-Base' {}

.class public auto ansi sealed beforefieldinit Base.Ratio extends [System.Runtime]System.Object
{
    .field public int32 Value
    .method public hidebysig specialname rtspecialname instance void .ctor(int32 'value') cil managed
    {
        ldarg.0
        call instance void [System.Runtime]System.Object::.ctor()
        ldarg.0
        ldarg.1
        stfld int32 Base.Ratio::Value
        ret
    }
}
