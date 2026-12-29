// C#で作れるが、この言語にはない機能を使う型
.assembly extern System.Runtime {}
.assembly extern System.Collections {}
.assembly extern System.Console {}
.assembly 'Test-Members' {}

// この言語では表せない型引数を持つ型の継承
.class public auto ansi beforefieldinit Members.Handlers extends class [System.Collections]System.Collections.Generic.List`1<class [System.Runtime]System.Action>
{
    .method public hidebysig specialname rtspecialname instance void .ctor() cil managed
    {
        ldarg.0
        call instance void class [System.Collections]System.Collections.Generic.List`1<class [System.Runtime]System.Action>::.ctor()
        ret
    }
}
.class public auto ansi beforefieldinit Members.Table`1<T> extends [System.Runtime]System.Object
{
    .field public int32 Size
    .field public static int32 Tables
    .method public hidebysig specialname rtspecialname instance void .ctor() cil managed
    {
        ldarg.0
        call instance void [System.Runtime]System.Object::.ctor()
        ret
    }
    .method public hidebysig instance int32 Rank() cil managed { ldc.i4.2 ret }
    .method public hidebysig static string Name<U>(!!U x) cil managed { ldstr "table" ret }
    .method public hidebysig instance void Fill(!T x) cil managed { ret }
    .class nested public auto ansi sealed Kind<T> extends [System.Runtime]System.Enum
    {
        .field public specialname rtspecialname int32 value__
        .field public static literal valuetype Members.Table`1/Kind<!T> Wide = int32(1)
    }
    .method public hidebysig instance valuetype Members.Table`1/Kind<!T> GetKind() cil managed { ldc.i4.1 ret }
}

// 値の大きさが違う`enum`
.class public auto ansi sealed Members.Signed extends [System.Runtime]System.Enum
{
    .field public specialname rtspecialname int8 value__
    .field public static literal valuetype Members.Signed Last = int8(-1)
}
.class public auto ansi sealed Members.Unsigned extends [System.Runtime]System.Enum
{
    .field public specialname rtspecialname uint16 value__
    .field public static literal valuetype Members.Unsigned Last = uint16(65535)
}
.class public auto ansi beforefieldinit Members.Grid extends class Members.Table`1<int32[0...,0...]>
{
    .method public hidebysig specialname rtspecialname instance void .ctor() cil managed
    {
        ldarg.0
        call instance void class Members.Table`1<int32[0...,0...]>::.ctor()
        ret
    }
}

// `System`にはない、`ValueType`と`Enum`の継承
.class public auto ansi beforefieldinit Members.ValueType extends [System.Runtime]System.Object
{
    .method public hidebysig specialname rtspecialname instance void .ctor() cil managed
    {
        ldarg.0
        call instance void [System.Runtime]System.Object::.ctor()
        ret
    }
    .method public hidebysig instance string Name() cil managed { ldstr "class" ret }
}
.class public auto ansi beforefieldinit Members.Enum extends Members.ValueType
{
    .method public hidebysig specialname rtspecialname instance void .ctor() cil managed
    {
        ldarg.0
        call instance void Members.ValueType::.ctor()
        ret
    }
}
.class public auto ansi beforefieldinit Members.Color extends Members.Enum
{
    .method public hidebysig specialname rtspecialname instance void .ctor() cil managed
    {
        ldarg.0
        call instance void Members.Enum::.ctor()
        ret
    }
}

// 継承元のフィールドを隠すフィールド
.class public auto ansi beforefieldinit Members.Base extends [System.Runtime]System.Object
{
    .field public int32 Value
    .field public int32 Other
    .method public hidebysig specialname rtspecialname instance void .ctor() cil managed
    {
        ldarg.0
        ldc.i4.1
        stfld int32 Members.Base::Value
        ldarg.0
        call instance void [System.Runtime]System.Object::.ctor()
        ret
    }
}
.class public auto ansi beforefieldinit Members.Derived extends Members.Base
{
    .field public string Value
    .field public int32[] Other
    .field public initonly class [System.Collections]System.Collections.Generic.List`1<int32> Items
    .method public hidebysig specialname rtspecialname instance void .ctor() cil managed
    {
        ldarg.0
        ldstr "derived"
        stfld string Members.Derived::Value
        ldarg.0
        newobj instance void class [System.Collections]System.Collections.Generic.List`1<int32>::.ctor()
        stfld class [System.Collections]System.Collections.Generic.List`1<int32> Members.Derived::Items
        ldarg.0
        call instance void Members.Base::.ctor()
        ret
    }
}

// 使えないものと、その理由
.class public auto ansi beforefieldinit Members.Unusable extends [System.Runtime]System.Object
{
    .field public static int32 modreq([System.Runtime]System.Runtime.CompilerServices.IsVolatile) Volatile
    .field public static literal string Null = nullref
    .field public static literal int32 Number = int32(3)
    .method public hidebysig specialname rtspecialname instance void .ctor() cil managed
    {
        ldarg.0
        call instance void [System.Runtime]System.Object::.ctor()
        ret
    }
    .method public hidebysig specialname instance void modreq([System.Runtime]System.Runtime.CompilerServices.IsExternalInit) Init(int32 'value') cil managed { ret }
    .method public hidebysig static void In(int32& modreq([System.Runtime]System.Runtime.InteropServices.InAttribute) x) cil managed { ret }
    .method public hidebysig static void Const(int32 modopt([System.Runtime]System.Runtime.CompilerServices.IsConst) x) cil managed { ret }
}

// `init`のプロパティがある型。古い.NETでも使えるライブラリは、印になる型を自分で宣言している
.class private abstract auto ansi sealed beforefieldinit System.Runtime.CompilerServices.IsExternalInit extends [System.Runtime]System.Object {}
.class public auto ansi beforefieldinit Members.Person`1<T> extends [System.Runtime]System.Object
{
    .field private string name
    .field private !T tag
    .method public hidebysig specialname rtspecialname instance void .ctor() cil managed
    {
        ldarg.0
        call instance void [System.Runtime]System.Object::.ctor()
        ret
    }
    .method public hidebysig specialname instance string get_Name() cil managed { ldarg.0 ldfld string class Members.Person`1<!T>::name ret }
    .method public hidebysig specialname instance void modreq([System.Runtime]System.Runtime.CompilerServices.IsExternalInit) set_Name(string 'value') cil managed { ldarg.0 ldarg.1 stfld string class Members.Person`1<!T>::name ret }
    .method public hidebysig specialname instance !T get_Tag() cil managed { ldarg.0 ldfld !0 class Members.Person`1<!T>::tag ret }
    .method public hidebysig specialname instance void modreq(System.Runtime.CompilerServices.IsExternalInit) set_Tag(!T 'value') cil managed { ldarg.0 ldarg.1 stfld !0 class Members.Person`1<!T>::tag ret }
}
.class public auto ansi beforefieldinit Members.Student extends class Members.Person`1<int32>
{
    .method public hidebysig specialname rtspecialname instance void .ctor() cil managed
    {
        ldarg.0
        call instance void class Members.Person`1<int32>::.ctor()
        ret
    }
}
.class public sequential ansi sealed beforefieldinit Members.Area extends [System.Runtime]System.ValueType
{
    .field private int32 width
    .method public hidebysig specialname instance int32 get_Width() cil managed { ldarg.0 ldfld int32 Members.Area::width ret }
    .method public hidebysig specialname instance void modreq(System.Runtime.CompilerServices.IsExternalInit) set_Width(int32 'value') cil managed { ldarg.0 ldarg.1 stfld int32 Members.Area::width ret }
}

// `System.IDisposable`を実装している型
.class public auto ansi beforefieldinit Members.Resource extends [System.Runtime]System.Object implements [System.Runtime]System.IDisposable
{
    .field public string Name
    .method public hidebysig specialname rtspecialname instance void .ctor() cil managed
    {
        ldarg.0
        call instance void [System.Runtime]System.Object::.ctor()
        ret
    }
    .method public hidebysig newslot virtual final instance void Dispose() cil managed
    {
        ldstr "dispose "
        ldarg.0
        ldfld string Members.Resource::Name
        call string [System.Runtime]System.String::Concat(string, string)
        call void [System.Console]System.Console::WriteLine(string)
        ret
    }
    // 他の型の中にある型
    .class nested public auto ansi beforefieldinit Inner extends Members.Resource
    {
        .method public hidebysig specialname rtspecialname instance void .ctor() cil managed
        {
            ldarg.0
            call instance void Members.Resource::.ctor()
            ret
        }
    }
    // `delegate void Reader(in int value)`
    .class nested public auto ansi sealed Reader extends [System.Runtime]System.MulticastDelegate
    {
        .method public hidebysig specialname rtspecialname instance void .ctor(object 'object', native int 'method') runtime managed {}
        .method public hidebysig newslot virtual instance void Invoke([in] int32& 'value') runtime managed {}
    }
    .class nested public auto ansi sealed Callback extends [System.Runtime]System.MulticastDelegate
    {
        .method public hidebysig specialname rtspecialname instance void .ctor(object 'object', native int 'method') runtime managed {}
        .method public hidebysig newslot virtual instance void Invoke() runtime managed {}
    }
}

// `System.Action`のイベント
.class public auto ansi beforefieldinit Members.Button extends [System.Runtime]System.Object
{
    .field private class [System.Runtime]System.Action handlers
    .method public hidebysig specialname rtspecialname instance void .ctor() cil managed
    {
        ldarg.0
        call instance void [System.Runtime]System.Object::.ctor()
        ret
    }
    .method public hidebysig specialname instance void add_Click(class [System.Runtime]System.Action 'value') cil managed
    {
        ldarg.0
        ldarg.0
        ldfld class [System.Runtime]System.Action Members.Button::handlers
        ldarg.1
        call class [System.Runtime]System.Delegate [System.Runtime]System.Delegate::Combine(class [System.Runtime]System.Delegate, class [System.Runtime]System.Delegate)
        castclass [System.Runtime]System.Action
        stfld class [System.Runtime]System.Action Members.Button::handlers
        ret
    }
    .method public hidebysig specialname instance void remove_Click(class [System.Runtime]System.Action 'value') cil managed
    {
        ldarg.0
        ldarg.0
        ldfld class [System.Runtime]System.Action Members.Button::handlers
        ldarg.1
        call class [System.Runtime]System.Delegate [System.Runtime]System.Delegate::Remove(class [System.Runtime]System.Delegate, class [System.Runtime]System.Delegate)
        castclass [System.Runtime]System.Action
        stfld class [System.Runtime]System.Action Members.Button::handlers
        ret
    }
    .method public hidebysig instance void Click() cil managed
    {
        ldarg.0
        ldfld class [System.Runtime]System.Action Members.Button::handlers
        dup
        brtrue.s IL_invoke
        pop
        ret
        IL_invoke: callvirt instance void [System.Runtime]System.Action::Invoke()
        ret
    }
}

// どちらを呼び出すのかが決まらないもの
.class interface public abstract auto ansi Members.ILeft
{
    .method public hidebysig newslot abstract virtual instance int32 Get() cil managed {}
    .method public hidebysig newslot abstract virtual instance int32 Same() cil managed {}
}
.class interface public abstract auto ansi Members.IRight
{
    .method public hidebysig newslot abstract virtual instance int32 Get() cil managed {}
}
.class interface public abstract auto ansi Members.IBoth implements Members.ILeft, Members.IRight
{
    // `ILeft.Same`を隠す
    .method public hidebysig newslot abstract virtual instance int32 Same() cil managed {}
}
.class public auto ansi beforefieldinit Members.Both extends [System.Runtime]System.Object implements Members.IBoth
{
    .method public hidebysig specialname rtspecialname instance void .ctor() cil managed
    {
        ldarg.0
        call instance void [System.Runtime]System.Object::.ctor()
        ret
    }
    .method private hidebysig newslot virtual final instance int32 Left() cil managed
    {
        .override Members.ILeft::Get
        ldc.i4.1
        ret
    }
    .method private hidebysig newslot virtual final instance int32 Right() cil managed
    {
        .override Members.IRight::Get
        ldc.i4.2
        ret
    }
    .method private hidebysig newslot virtual final instance int32 LeftSame() cil managed
    {
        .override Members.ILeft::Same
        ldc.i4.3
        ret
    }
    .method private hidebysig newslot virtual final instance int32 BothSame() cil managed
    {
        .override Members.IBoth::Same
        ldc.i4.4
        ret
    }
    .method public hidebysig static string Pair(int32 x, object y) cil managed { ldstr "int, object" ret }
    .method public hidebysig static string Pair(object x, int32 y) cil managed { ldstr "object, int" ret }
    .method public hidebysig static string One(class Members.ILeft x) cil managed { ldstr "left" ret }
    .method public hidebysig static string One(class Members.IRight x) cil managed { ldstr "right" ret }
}
.class public sequential ansi sealed Members.Large extends [System.Runtime]System.ValueType
{
    .size 70000
    .field public int32 X
}
.class public sequential ansi sealed Members.Endless extends [System.Runtime]System.ValueType
{
    .field public valuetype Members.Endless X
    .field public valuetype Members.Endless Y
}
.class public sequential ansi sealed Members.Growing`1<T> extends [System.Runtime]System.ValueType
{
    .field public valuetype Members.Growing`1<valuetype [System.Runtime]System.ValueTuple`2<!T, !T>> X
    .field public class [System.Runtime]System.Func`1<valuetype Members.Growing`1<valuetype [System.Runtime]System.ValueTuple`2<!T, !T>>> Y
}
.class public sequential ansi sealed Members.Spreading`2<T, U> extends [System.Runtime]System.ValueType
{
    .field public class Members.Generic`1<valuetype Members.Spreading`2<class Members.Generic`1<!T>, !U>> X
    .field public class Members.Generic`1<valuetype Members.Spreading`2<!T, class Members.Generic`1<!U>>> Y
}
.class public auto ansi beforefieldinit Members.Generic`1<T> extends [System.Runtime]System.Object
{
}
