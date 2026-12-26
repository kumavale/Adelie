.assembly extern System.Runtime {}
.assembly extern 'Test-Base' {}
.assembly 'Test-Shapes' {}

.class public auto ansi sealed Shapes.Visitor extends [System.Runtime]System.MulticastDelegate
{
    .method public hidebysig specialname rtspecialname instance void .ctor(object 'object', native int 'method') runtime managed {}
    .method public hidebysig newslot virtual instance void Invoke(int32 n, string name) runtime managed {}
}

.class interface public abstract auto ansi Shapes.IShape
{
    .method public hidebysig newslot abstract virtual instance int32 Area() cil managed {}
}

.class public abstract auto ansi beforefieldinit Shapes.Shape extends [System.Runtime]System.Object implements Shapes.IShape
{
    .field public string Name
    .field public static literal int32 Kinds = int32(-3)
    .method family hidebysig specialname rtspecialname instance void .ctor() cil managed
    {
        ldarg.0
        call instance void [System.Runtime]System.Object::.ctor()
        ret
    }
    .method public hidebysig newslot abstract virtual instance int32 Area() cil managed {}
    .method public hidebysig newslot virtual instance string Describe() cil managed
    {
        ldstr "shape "
        ldarg.0
        ldfld string Shapes.Shape::Name
        call string [System.Runtime]System.String::Concat(string, string)
        ret
    }
}

.class public auto ansi beforefieldinit Shapes.Circle extends Shapes.Shape
{
    .field private int32 radius
    .method public hidebysig specialname rtspecialname instance void .ctor(int32 radius) cil managed
    {
        ldarg.0
        call instance void Shapes.Shape::.ctor()
        ldarg.0
        ldarg.1
        stfld int32 Shapes.Circle::radius
        ldarg.0
        ldstr "circle"
        stfld string Shapes.Shape::Name
        ret
    }
    .method public hidebysig virtual instance int32 Area() cil managed
    {
        ldarg.0
        ldfld int32 Shapes.Circle::radius
        dup
        mul
        ldc.i4.3
        mul
        ret
    }
    .method public hidebysig instance int32 Scaled(class ['Test-Base']Base.Ratio ratio) cil managed
    {
        ldarg.0
        callvirt instance int32 Shapes.Shape::Area()
        ldarg.1
        ldfld int32 ['Test-Base']Base.Ratio::Value
        mul
        ret
    }
    .method public hidebysig instance void Visit(class Shapes.Visitor visitor) cil managed
    {
        ldarg.1
        ldarg.0
        ldfld int32 Shapes.Circle::radius
        ldarg.0
        ldfld string Shapes.Shape::Name
        callvirt instance void Shapes.Visitor::Invoke(int32, string)
        ret
    }
}

.class public sequential ansi sealed beforefieldinit Shapes.Vector extends [System.Runtime]System.ValueType
{
    .field public int32 X
    .field public int32 Y
    .method public hidebysig specialname rtspecialname instance void .ctor(int32 x, int32 y) cil managed
    {
        ldarg.0
        ldarg.1
        stfld int32 Shapes.Vector::X
        ldarg.0
        ldarg.2
        stfld int32 Shapes.Vector::Y
        ret
    }
    .method public hidebysig instance void Scale(int32 n) cil managed
    {
        ldarg.0
        ldarg.0
        ldfld int32 Shapes.Vector::X
        ldarg.1
        mul
        stfld int32 Shapes.Vector::X
        ldarg.0
        ldarg.0
        ldfld int32 Shapes.Vector::Y
        ldarg.1
        mul
        stfld int32 Shapes.Vector::Y
        ret
    }
}

.class public abstract auto ansi sealed beforefieldinit Shapes.Util extends [System.Runtime]System.Object
{
    .method public hidebysig static int32 Total(class Shapes.IShape a, class Shapes.Shape b) cil managed
    {
        ldarg.0
        callvirt instance int32 Shapes.IShape::Area()
        ldarg.1
        callvirt instance int32 Shapes.Shape::Area()
        add
        ret
    }
    .method public hidebysig static class [System.Runtime]System.Action`1<!!T> Twice<T>(class [System.Runtime]System.Action`1<!!T> action) cil managed
    {
        ldarg.0
        ldarg.0
        call class [System.Runtime]System.Delegate [System.Runtime]System.Delegate::Combine(class [System.Runtime]System.Delegate, class [System.Runtime]System.Delegate)
        castclass class [System.Runtime]System.Action`1<!!T>
        ret
    }
}
