// 省略できる引数のあるメソッド
.assembly extern System.Runtime {}
.assembly 'Test-Defaults' {}

.class public auto ansi sealed Defaults.Level extends [System.Runtime]System.Enum
{
    .field public specialname rtspecialname uint8 value__
    .field public static literal valuetype Defaults.Level Low = uint8(1)
    .field public static literal valuetype Defaults.Level High = uint8(200)
}
.class public sequential ansi sealed beforefieldinit Defaults.Size extends [System.Runtime]System.ValueType
{
    .field public int32 Width
    .field public int64 Height
}

.class public auto ansi beforefieldinit Defaults.Values extends [System.Runtime]System.Object
{
    .field public string Name
    .method public hidebysig specialname rtspecialname instance void .ctor([opt] string name) cil managed
    {
        .param [1] = "none"
        ldarg.0
        call instance void [System.Runtime]System.Object::.ctor()
        ldarg.0
        ldarg.1
        stfld string Defaults.Values::Name
        ret
    }
    // 数値の既定値
    .method public hidebysig static string Numbers([opt] int8 a, [opt] uint32 b, [opt] int64 c, [opt] float32 d, [opt] float64 e) cil managed
    {
        .param [1] = int8(-1)
        .param [2] = uint32(4000000000)
        .param [3] = int64(5000000000)
        .param [4] = float32(1.5)
        .param [5] = float64(-2.5)
        ldstr "{0} {1} {2}"
        ldarg.0
        box [System.Runtime]System.SByte
        ldarg.1
        box [System.Runtime]System.UInt32
        ldarg.2
        box [System.Runtime]System.Int64
        call string [System.Runtime]System.String::Format(string, object, object, object)
        ldstr " {0} {1}"
        ldarg.3
        box [System.Runtime]System.Single
        ldarg.s e
        box [System.Runtime]System.Double
        call string [System.Runtime]System.String::Format(string, object, object)
        call string [System.Runtime]System.String::Concat(string, string)
        ret
    }
    // 数値ではない既定値
    .method public hidebysig static string Others([opt] bool a, [opt] char b, [opt] valuetype Defaults.Level c) cil managed
    {
        .param [1] = bool(true)
        .param [2] = char(0x0041)
        .param [3] = uint8(200)
        ldstr "{0} {1} {2}"
        ldarg.0
        box [System.Runtime]System.Boolean
        ldarg.1
        box [System.Runtime]System.Char
        ldarg.2
        box Defaults.Level
        call string [System.Runtime]System.String::Format(string, object, object, object)
        ret
    }
    // `null`と、構造体と型引数の`default`
    .method public hidebysig static bool Nulls<T>([opt] string a, [opt] object b, [opt] int32[] c, [opt] !!T d) cil managed
    {
        .param [1] = nullref
        .param [2] = nullref
        .param [3] = nullref
        .param [4] = nullref
        .maxstack 4
        ldarg.0
        ldnull
        ceq
        ldarg.1
        ldnull
        ceq
        and
        ldarg.2
        ldnull
        ceq
        and
        ret
    }
    .method public hidebysig static int64 Sum([opt] valuetype Defaults.Size size, int32 rest) cil managed
    {
        .param [1] = nullref
        ldarga.s size
        ldfld int64 Defaults.Size::Height
        ldarg.1
        conv.i8
        add
        ret
    }
    .method public hidebysig static !!T Default<T>([opt] !!T x) cil managed
    {
        .param [1] = nullref
        ldarg.0
        ret
    }
    // 引数を省略しないものを優先する
    .method public hidebysig static string Choose(int32 a) cil managed { ldstr "one" ret }
    .method public hidebysig static string Choose(int32 a, [opt] int32 b) cil managed
    {
        .param [2] = int32(0)
        ldstr "two"
        ret
    }
    .method public hidebysig static string Choose(object a) cil managed { ldstr "object" ret }
    .method public hidebysig static string Choose(string a, [opt] string b) cil managed
    {
        .param [2] = nullref
        ldstr "string"
        ret
    }
    // 名前が予約語のものと、名前のないもの
    .method public hidebysig static int32 Names(int32 'match', int32 'type', int32) cil managed
    {
        ldarg.0
        ldarg.1
        sub
        ldarg.2
        add
        ret
    }
    // 既定値を使えないもの
    .method public hidebysig static void NoValue([opt] int32 a) cil managed { ret }
    .method public hidebysig static void WrongType([opt] int32 a) cil managed { .param [1] = "1" ret }
    .method public hidebysig static void WrongSize([opt] int64 a) cil managed { .param [1] = int32(1) ret }
    .method public hidebysig static void NotOptional(int32 a) cil managed { .param [1] = int32(1) ret }
    .method public hidebysig static void Reference([opt] int32& a) cil managed { .param [1] = nullref ret }
    .method public hidebysig static void Generic<T>([opt] !!T a) cil managed { .param [1] = int32(1) ret }
}
