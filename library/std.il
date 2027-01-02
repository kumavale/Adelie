// 標準ライブラリのうち、Adelieではまだ書けないもの。
// コンパイラに埋め込まれ、コンパイル時に`adelie_std.dll`として出力される

.assembly extern System.Runtime {}
.assembly extern System.Collections {}
.assembly extern System.Console {}
.assembly extern System.Runtime.InteropServices {}
.assembly extern System.Threading {}
.assembly 'adelie_std' {}
.module 'adelie_std.dll'

// クロージャが参照する変数の値を入れる。変数を宣言した関数と、クロージャが、同じインスタンスを共有する
.class public auto ansi sealed beforefieldinit 'cell`1'<T> extends [System.Runtime]System.Object {
    .field public !T 'value'
    .method public hidebysig specialname rtspecialname instance void .ctor() cil managed {
        ldarg.0
        call instance void [System.Runtime]System.Object::.ctor()
        ret
    }
}

// `Drop`を実装しているか、後始末が必要な値をフィールドに持つ、構造体と`enum`。
// プログラムの型には、名前に`<`を含む関数はないので、同じ名前にならない
.class interface public abstract auto ansi 'droppable' {
    // `Drop`の`drop`を呼び出した後で、フィールドの後始末をする
    .method public hidebysig newslot abstract virtual instance void '<drop>'() cil managed {}
    // フィールドの後始末が必要なくても、`<drop>`を呼び出す必要があるか
    .method public hidebysig newslot abstract virtual instance bool '<has drop>'() cil managed {}
}

// `Box`。.NETのクラスとして使う場合は、中身の値と同じように表示したり比較したりする
.class public auto ansi sealed beforefieldinit 'box`1'<T> extends [System.Runtime]System.Object implements 'droppable' {
    .field public !T 'value'
    .method public hidebysig specialname rtspecialname instance void .ctor(!T 'value') cil managed {
        ldarg.0
        call instance void [System.Runtime]System.Object::.ctor()
        ldarg.0
        ldarg 'value'
        stfld !0 class 'box`1'<!T>::'value'
        ret
    }
    .method public hidebysig newslot virtual final instance void '<drop>'() cil managed {
        ldarg.0
        ldflda !0 class 'box`1'<!T>::'value'
        call void 'std'::'drop_at'<!T>(!!0&)
        ret
    }
    .method public hidebysig newslot virtual final instance bool '<has drop>'() cil managed {
        ldc.i4.0
        ret
    }
    .method public hidebysig virtual instance string ToString() cil managed {
        ldarg.0
        ldfld !0 class 'box`1'<!T>::'value'
        box !T
        call string [System.Runtime]System.Convert::ToString(object)
        ret
    }
    .method public hidebysig virtual instance int32 GetHashCode() cil managed {
        ldarg.0
        ldfld !0 class 'box`1'<!T>::'value'
        call int32 [System.Runtime]System.HashCode::Combine<!T>(!!0)
        ret
    }
    .method public hidebysig virtual instance bool Equals(object other) cil managed {
        .locals init (class 'box`1'<!T> 'boxed')
        ldarg other
        isinst class 'box`1'<!T>
        stloc 'boxed'
        ldloc 'boxed'
        brfalse IL_other
        ldarg.0
        ldfld !0 class 'box`1'<!T>::'value'
        box !T
        ldloc 'boxed'
        ldfld !0 class 'box`1'<!T>::'value'
        box !T
        call bool [System.Runtime]System.Object::Equals(object, object)
        ret
    IL_other:
        ldc.i4.0
        ret
    }
}

// `System.IDisposable`を実装している.NETのクラスの、所有している値。使い終わると、`Dispose`を呼び出す。
// .NETのクラスとして使う場合は、中の値と同じように表示したり比較したりする
.class public sequential ansi sealed beforefieldinit 'owned`1'<T> extends [System.Runtime]System.ValueType implements 'droppable' {
    .field public !T 'value'
    .method public hidebysig specialname rtspecialname instance void .ctor(!T 'value') cil managed aggressiveinlining {
        ldarg.0
        ldarg 'value'
        stfld !0 valuetype 'owned`1'<!T>::'value'
        ret
    }
    .method public hidebysig newslot virtual final instance void '<drop>'() cil managed {
        .locals init (class [System.Runtime]System.IDisposable disposable)
        ldarg.0
        ldfld !0 valuetype 'owned`1'<!T>::'value'
        box !T
        isinst [System.Runtime]System.IDisposable
        stloc disposable
        ldloc disposable
        brfalse IL_end
        ldloc disposable
        callvirt instance void [System.Runtime]System.IDisposable::Dispose()
    IL_end:
        ret
    }
    .method public hidebysig newslot virtual final instance bool '<has drop>'() cil managed {
        ldc.i4.1
        ret
    }
    .method public hidebysig virtual instance string ToString() cil managed {
        ldarg.0
        ldfld !0 valuetype 'owned`1'<!T>::'value'
        box !T
        call string [System.Runtime]System.Convert::ToString(object)
        ret
    }
    .method public hidebysig virtual instance int32 GetHashCode() cil managed {
        ldarg.0
        ldfld !0 valuetype 'owned`1'<!T>::'value'
        call int32 [System.Runtime]System.HashCode::Combine<!T>(!!0)
        ret
    }
    .method public hidebysig virtual instance bool Equals(object other) cil managed {
        .maxstack 2
        ldarg other
        isinst valuetype 'owned`1'<!T>
        brfalse IL_other
        ldarg.0
        ldfld !0 valuetype 'owned`1'<!T>::'value'
        box !T
        ldarg other
        unbox valuetype 'owned`1'<!T>
        ldfld !0 valuetype 'owned`1'<!T>::'value'
        box !T
        call bool [System.Runtime]System.Object::Equals(object, object)
        ret
    IL_other:
        ldc.i4.0
        ret
    }
}

// `&T`。参照している間は元の値が変わらないので、値のコピーを持つ。元の値を所有していないので、`droppable`を実装しない。
// .NETのクラスとして使う場合は、中の値と同じように表示したり比較したりする
.class public sequential ansi sealed beforefieldinit 'ref`1'<T> extends [System.Runtime]System.ValueType {
    .field public !T 'value'
    .method public hidebysig specialname rtspecialname instance void .ctor(!T 'value') cil managed aggressiveinlining {
        ldarg.0
        ldarg 'value'
        stfld !0 valuetype 'ref`1'<!T>::'value'
        ret
    }
    .method public hidebysig virtual instance string ToString() cil managed {
        ldarg.0
        ldfld !0 valuetype 'ref`1'<!T>::'value'
        box !T
        call string [System.Runtime]System.Convert::ToString(object)
        ret
    }
    .method public hidebysig virtual instance int32 GetHashCode() cil managed {
        ldarg.0
        ldfld !0 valuetype 'ref`1'<!T>::'value'
        call int32 [System.Runtime]System.HashCode::Combine<!T>(!!0)
        ret
    }
    .method public hidebysig virtual instance bool Equals(object other) cil managed {
        .maxstack 2
        ldarg other
        isinst valuetype 'ref`1'<!T>
        brfalse IL_other
        ldarg.0
        ldfld !0 valuetype 'ref`1'<!T>::'value'
        box !T
        ldarg other
        unbox valuetype 'ref`1'<!T>
        ldfld !0 valuetype 'ref`1'<!T>::'value'
        box !T
        call bool [System.Runtime]System.Object::Equals(object, object)
        ret
    IL_other:
        ldc.i4.0
        ret
    }
}

// `T`型の値の後始末について、型ごとに1回だけ調べた結果
.class public abstract auto ansi sealed beforefieldinit 'drops`1'<T> extends [System.Runtime]System.Object {
    // 後始末が必要か
    .field public static initonly bool 'needed'
    // `droppable`の`<drop>`だけで、後始末ができるか
    .field public static initonly bool 'is_droppable'
    .method private hidebysig specialname rtspecialname static void .cctor() cil managed {
        .maxstack 2
        ldtoken 'droppable'
        call class [System.Runtime]System.Type [System.Runtime]System.Type::GetTypeFromHandle(valuetype [System.Runtime]System.RuntimeTypeHandle)
        ldtoken !T
        call class [System.Runtime]System.Type [System.Runtime]System.Type::GetTypeFromHandle(valuetype [System.Runtime]System.RuntimeTypeHandle)
        callvirt instance bool [System.Runtime]System.Type::IsAssignableFrom(class [System.Runtime]System.Type)
        stsfld bool class 'drops`1'<!T>::'is_droppable'
        ldtoken !T
        call class [System.Runtime]System.Type [System.Runtime]System.Type::GetTypeFromHandle(valuetype [System.Runtime]System.RuntimeTypeHandle)
        newobj instance void class [System.Collections]System.Collections.Generic.HashSet`1<class [System.Runtime]System.Type>::.ctor()
        call bool 'std'::'needs_drop'(class [System.Runtime]System.Type, class [System.Collections]System.Collections.Generic.HashSet`1<class [System.Runtime]System.Type>)
        stsfld bool class 'drops`1'<!T>::'needed'
        ret
    }
}

// `once`の値
.class public abstract auto ansi sealed beforefieldinit 'once`1'<class T> extends [System.Runtime]System.Object {
    .field public static !T 'value'
}

.class public auto ansi sealed 'std' extends [System.Runtime]System.Object {
    // 小数から整数への変換。ILの`conv`は、範囲を超えた場合の結果が決まっていないので、最も近い値にする。NaNは0になる
    .method public static hidebysig int64 'to_int'(float64 'value', int64 'min', int64 'max') cil managed {
        .maxstack 2
        ldarg 'value'
        ldarg 'value'
        beq IL_number
        ldc.i4.0
        conv.i8
        ret
    IL_number:
        ldarg 'value'
        ldarg 'min'
        conv.r8
        bgt IL_above
        ldarg 'min'
        ret
    IL_above:
        ldarg 'value'
        ldarg 'max'
        conv.r8
        blt IL_below
        ldarg 'max'
        ret
    IL_below:
        ldarg 'value'
        conv.i8
        ret
    }

    .method public static hidebysig unsigned int64 'to_u64'(float64 'value') cil managed {
        .maxstack 2
        ldarg 'value'
        ldc.r8 0.0
        bgt IL_positive
        ldc.i4.0
        conv.i8
        ret
    IL_positive:
        ldarg 'value'
        ldc.r8 18446744073709551616.0
        blt IL_below
        ldc.i4.m1
        conv.i8
        ret
    IL_below:
        ldarg 'value'
        conv.u8
        ret
    }

    // 例外の`message`に、発生したソースの中の場所を加える
    .method private static hidebysig string 'with_location'(string message, string location) cil managed {
        .maxstack 4
        ldarg message
        ldstr " ("
        ldarg location
        ldstr ")"
        call string [System.Runtime]System.String::Concat(string, string, string, string)
        ret
    }

    // 番号が範囲の外になっている
    .method public static hidebysig void 'throw_index'(string message, string location) cil managed {
        .maxstack 2
        ldarg message
        ldarg location
        call string 'std'::'with_location'(string, string)
        newobj instance void [System.Runtime]System.IndexOutOfRangeException::.ctor(string)
        throw
    }

    // `HashMap`にキーがない
    .method public static hidebysig void 'throw_key'(string message, string location) cil managed {
        .maxstack 2
        ldarg message
        ldarg location
        call string 'std'::'with_location'(string, string)
        newobj instance void [System.Runtime]System.Collections.Generic.KeyNotFoundException::.ctor(string)
        throw
    }

    // `0`で割ろうとしている
    .method public static hidebysig void 'throw_division'(string location) cil managed {
        .maxstack 2
        ldstr "division by zero"
        ldarg location
        call string 'std'::'with_location'(string, string)
        newobj instance void [System.Runtime]System.DivideByZeroException::.ctor(string)
        throw
    }

    // `len`個の値の番号`index`が、範囲の外になっている
    .method public static hidebysig void 'out_of_range'(int32 len, int32 index, string location) cil managed {
        .maxstack 4
        call class [System.Runtime]System.Globalization.CultureInfo [System.Runtime]System.Globalization.CultureInfo::get_InvariantCulture()
        ldstr "index out of range: the length is {0}, but the index is {1}"
        ldarg len
        box [System.Runtime]System.Int32
        ldarg index
        box [System.Runtime]System.Int32
        call string [System.Runtime]System.String::Format(class [System.Runtime]System.IFormatProvider, string, object, object)
        ldarg location
        call void 'std'::'throw_index'(string, string)
        ldnull
        throw
    }

    // `items[index]`の値
    .method public static hidebysig !!T 'item'<T>(!!T[] items, int32 index, string location) cil managed aggressiveinlining {
        .maxstack 3
        ldarg index
        ldarg items
        ldlen
        conv.i4
        blt.un IL_found
        ldarg items
        ldlen
        conv.i4
        ldarg index
        ldarg location
        call void 'std'::'out_of_range'(int32, int32, string)
    IL_found:
        ldarg items
        ldarg index
        ldelem !!T
        ret
    }
    .method public static hidebysig !!T 'item'<T>(class [System.Collections]System.Collections.Generic.List`1<!!T> items, int32 index, string location) cil managed aggressiveinlining {
        .maxstack 3
        ldarg index
        ldarg items
        callvirt instance int32 class [System.Collections]System.Collections.Generic.List`1<!!T>::get_Count()
        blt.un IL_found
        ldarg items
        callvirt instance int32 class [System.Collections]System.Collections.Generic.List`1<!!T>::get_Count()
        ldarg index
        ldarg location
        call void 'std'::'out_of_range'(int32, int32, string)
    IL_found:
        ldarg items
        ldarg index
        callvirt instance !0 class [System.Collections]System.Collections.Generic.List`1<!!T>::get_Item(int32)
        ret
    }

    // `items[index]`のアドレス
    .method public static hidebysig !!T& 'item_ref'<T>(!!T[] items, int32 index, string location) cil managed aggressiveinlining {
        .maxstack 3
        ldarg index
        ldarg items
        ldlen
        conv.i4
        blt.un IL_found
        ldarg items
        ldlen
        conv.i4
        ldarg index
        ldarg location
        call void 'std'::'out_of_range'(int32, int32, string)
    IL_found:
        ldarg items
        ldarg index
        readonly. ldelema !!T
        ret
    }
    .method public static hidebysig !!T& 'item_ref'<T>(class [System.Collections]System.Collections.Generic.List`1<!!T> items, int32 index, string location) cil managed aggressiveinlining {
        .maxstack 3
        .locals init (valuetype [System.Runtime]System.Span`1<!!T> span)
        ldarg items
        call valuetype [System.Runtime]System.Span`1<!!0> [System.Runtime.InteropServices]System.Runtime.InteropServices.CollectionsMarshal::AsSpan<!!T>(class [System.Collections]System.Collections.Generic.List`1<!!0>)
        stloc span
        ldarg index
        ldloca span
        call instance int32 valuetype [System.Runtime]System.Span`1<!!T>::get_Length()
        blt.un IL_found
        ldloca span
        call instance int32 valuetype [System.Runtime]System.Span`1<!!T>::get_Length()
        ldarg index
        ldarg location
        call void 'std'::'out_of_range'(int32, int32, string)
    IL_found:
        ldloca span
        ldarg index
        call instance !0& valuetype [System.Runtime]System.Span`1<!!T>::get_Item(int32)
        ret
    }

    // `items[index] = value`。元の値の後始末はしない
    .method public static hidebysig void 'set_item'<T>(!!T[] items, int32 index, !!T 'value', string location) cil managed aggressiveinlining {
        .maxstack 3
        ldarg index
        ldarg items
        ldlen
        conv.i4
        blt.un IL_found
        ldarg items
        ldlen
        conv.i4
        ldarg index
        ldarg location
        call void 'std'::'out_of_range'(int32, int32, string)
    IL_found:
        ldarg items
        ldarg index
        ldarg 'value'
        stelem !!T
        ret
    }
    .method public static hidebysig void 'set_item'<T>(class [System.Collections]System.Collections.Generic.List`1<!!T> items, int32 index, !!T 'value', string location) cil managed aggressiveinlining {
        .maxstack 3
        ldarg index
        ldarg items
        callvirt instance int32 class [System.Collections]System.Collections.Generic.List`1<!!T>::get_Count()
        blt.un IL_found
        ldarg items
        callvirt instance int32 class [System.Collections]System.Collections.Generic.List`1<!!T>::get_Count()
        ldarg index
        ldarg location
        call void 'std'::'out_of_range'(int32, int32, string)
    IL_found:
        ldarg items
        ldarg index
        ldarg 'value'
        callvirt instance void class [System.Collections]System.Collections.Generic.List`1<!!T>::set_Item(int32, !0)
        ret
    }

    // 整数を割る数`value`。`0`の場合は、例外を発生させる
    .method public static hidebysig int32 'divisor'(int32 'value', string location) cil managed aggressiveinlining {
        .maxstack 2
        ldarg 'value'
        brtrue IL_valid
        ldarg location
        call void 'std'::'throw_division'(string)
    IL_valid:
        ldarg 'value'
        ret
    }
    .method public static hidebysig int64 'divisor'(int64 'value', string location) cil managed aggressiveinlining {
        .maxstack 2
        ldarg 'value'
        brtrue IL_valid
        ldarg location
        call void 'std'::'throw_division'(string)
    IL_valid:
        ldarg 'value'
        ret
    }

    // 割り算。ILの`div`と`rem`は、最小値を`-1`で割ると例外になるので、範囲を超えた部分を捨てる
    .method public static hidebysig int32 'div'(int32 'left', int32 'right') cil managed aggressiveinlining {
        .maxstack 2
        ldarg 'right'
        ldc.i4.m1
        beq IL_wrap
        ldarg 'left'
        ldarg 'right'
        div
        ret
    IL_wrap:
        ldarg 'left'
        neg
        ret
    }

    .method public static hidebysig int32 'rem'(int32 'left', int32 'right') cil managed aggressiveinlining {
        .maxstack 2
        ldarg 'right'
        ldc.i4.m1
        beq IL_wrap
        ldarg 'left'
        ldarg 'right'
        rem
        ret
    IL_wrap:
        ldc.i4.0
        ret
    }

    .method public static hidebysig int64 'div'(int64 'left', int64 'right') cil managed aggressiveinlining {
        .maxstack 2
        ldarg 'right'
        ldc.i4.m1
        conv.i8
        beq IL_wrap
        ldarg 'left'
        ldarg 'right'
        div
        ret
    IL_wrap:
        ldarg 'left'
        neg
        ret
    }

    .method public static hidebysig int64 'rem'(int64 'left', int64 'right') cil managed aggressiveinlining {
        .maxstack 2
        ldarg 'right'
        ldc.i4.m1
        conv.i8
        beq IL_wrap
        ldarg 'left'
        ldarg 'right'
        rem
        ret
    IL_wrap:
        ldc.i4.0
        conv.i8
        ret
    }

    // `type`型の値の後始末が必要か。`visited`は、既に調べた型
    .method public static hidebysig bool 'needs_drop'(class [System.Runtime]System.Type 'type', class [System.Collections]System.Collections.Generic.HashSet`1<class [System.Runtime]System.Type> visited) cil managed {
        .maxstack 3
        .locals init (class [System.Runtime]System.Type definition, class [System.Runtime]System.Reflection.FieldInfo[] fields, class [System.Runtime]System.Type[] args, int32 i)
        ldarg visited
        ldarg 'type'
        callvirt instance bool class [System.Collections]System.Collections.Generic.HashSet`1<class [System.Runtime]System.Type>::Add(!0)
        brfalse IL_no
        // 中の型に終わりがない場合は、必要だということにする
        ldarg visited
        callvirt instance int32 class [System.Collections]System.Collections.Generic.HashSet`1<class [System.Runtime]System.Type>::get_Count()
        ldc.i4 1000
        bgt IL_yes
        ldarg 'type'
        callvirt instance bool [System.Runtime]System.Type::get_IsArray()
        brfalse IL_not_array
        ldarg 'type'
        callvirt instance class [System.Runtime]System.Type [System.Runtime]System.Type::GetElementType()
        ldarg visited
        call bool 'std'::'needs_drop'(class [System.Runtime]System.Type, class [System.Collections]System.Collections.Generic.HashSet`1<class [System.Runtime]System.Type>)
        ret
    IL_not_array:
        ldtoken 'droppable'
        call class [System.Runtime]System.Type [System.Runtime]System.Type::GetTypeFromHandle(valuetype [System.Runtime]System.RuntimeTypeHandle)
        ldarg 'type'
        callvirt instance bool [System.Runtime]System.Type::IsAssignableFrom(class [System.Runtime]System.Type)
        brfalse IL_not_droppable
        // `dyn Shape`の値は、どの型が入っているのかが、実行する時まで分からない
        ldarg 'type'
        call instance bool [System.Runtime]System.Type::get_IsAbstract()
        brtrue IL_yes
        ldarg 'type'
        call object [System.Runtime]System.Runtime.CompilerServices.RuntimeHelpers::GetUninitializedObject(class [System.Runtime]System.Type)
        castclass 'droppable'
        callvirt instance bool 'droppable'::'<has drop>'()
        brtrue IL_yes
        ldarg 'type'
        callvirt instance class [System.Runtime]System.Reflection.FieldInfo[] [System.Runtime]System.Type::GetFields()
        stloc fields
        br IL_next_field
    IL_field:
        ldloc fields
        ldloc i
        ldelem.ref
        callvirt instance class [System.Runtime]System.Type [System.Runtime]System.Reflection.FieldInfo::get_FieldType()
        ldarg visited
        call bool 'std'::'needs_drop'(class [System.Runtime]System.Type, class [System.Collections]System.Collections.Generic.HashSet`1<class [System.Runtime]System.Type>)
        brtrue IL_yes
        ldloc i
        ldc.i4.1
        add
        stloc i
    IL_next_field:
        ldloc i
        ldloc fields
        ldlen
        conv.i4
        blt IL_field
        br IL_no
    IL_not_droppable:
        ldarg 'type'
        callvirt instance bool [System.Runtime]System.Type::get_IsGenericType()
        brfalse IL_no
        // `Vec`とタプル
        ldarg 'type'
        callvirt instance class [System.Runtime]System.Type [System.Runtime]System.Type::GetGenericTypeDefinition()
        stloc definition
        ldloc definition
        ldtoken [System.Collections]System.Collections.Generic.List`1
        call class [System.Runtime]System.Type [System.Runtime]System.Type::GetTypeFromHandle(valuetype [System.Runtime]System.RuntimeTypeHandle)
        beq IL_container
        ldtoken [System.Runtime]System.Runtime.CompilerServices.ITuple
        call class [System.Runtime]System.Type [System.Runtime]System.Type::GetTypeFromHandle(valuetype [System.Runtime]System.RuntimeTypeHandle)
        ldarg 'type'
        callvirt instance bool [System.Runtime]System.Type::IsAssignableFrom(class [System.Runtime]System.Type)
        brfalse IL_no
    IL_container:
        ldarg 'type'
        callvirt instance class [System.Runtime]System.Type[] [System.Runtime]System.Type::GetGenericArguments()
        stloc args
        br IL_next_arg
    IL_arg:
        ldloc args
        ldloc i
        ldelem.ref
        ldarg visited
        call bool 'std'::'needs_drop'(class [System.Runtime]System.Type, class [System.Collections]System.Collections.Generic.HashSet`1<class [System.Runtime]System.Type>)
        brtrue IL_yes
        ldloc i
        ldc.i4.1
        add
        stloc i
    IL_next_arg:
        ldloc i
        ldloc args
        ldlen
        conv.i4
        blt IL_arg
    IL_no:
        ldc.i4.0
        ret
    IL_yes:
        ldc.i4.1
        ret
    }

    // `type`型だと宣言した場所にある、`value`の後始末をする。`type`型の値の後始末が必要な場合だけ呼び出す
    .method private static hidebysig void 'drop_object'(class [System.Runtime]System.Type 'type', object 'value') cil managed {
        .maxstack 4
        .locals init (class [System.Runtime]System.Collections.IList items, class [System.Runtime]System.Runtime.CompilerServices.ITuple 'tuple', class [System.Runtime]System.Type[] args, int32 i, class [System.Runtime]System.Exception 'first')
        ldarg 'value'
        isinst 'droppable'
        brfalse IL_not_droppable
        ldarg 'value'
        castclass 'droppable'
        callvirt instance void 'droppable'::'<drop>'()
        ret
    IL_not_droppable:
        ldarg 'value'
        isinst [System.Runtime]System.Collections.IList
        stloc items
        ldloc items
        brfalse IL_not_list
        ldarg 'type'
        callvirt instance bool [System.Runtime]System.Type::get_IsArray()
        brtrue IL_array
        ldarg 'type'
        callvirt instance class [System.Runtime]System.Type[] [System.Runtime]System.Type::GetGenericArguments()
        ldc.i4.0
        ldelem.ref
        br IL_element_type
    IL_array:
        ldarg 'type'
        callvirt instance class [System.Runtime]System.Type [System.Runtime]System.Type::GetElementType()
    IL_element_type:
        starg 'type'
    IL_items:
        .try {
            br IL_next_item
        IL_item:
            ldloc i
            ldc.i4.1
            add
            stloc i
            ldarg 'type'
            ldloc items
            ldloc i
            ldc.i4.1
            sub
            callvirt instance object [System.Runtime]System.Collections.IList::get_Item(int32)
            call void 'std'::'drop_object'(class [System.Runtime]System.Type, object)
        IL_next_item:
            ldloc i
            ldloc items
            callvirt instance int32 [System.Runtime]System.Collections.ICollection::get_Count()
            blt IL_item
            leave IL_end
        } catch [System.Runtime]System.Exception {
            ldloca 'first'
            call void 'std'::'keep_first'(class [System.Runtime]System.Exception, class [System.Runtime]System.Exception&)
            leave IL_items
        }
    IL_not_list:
        ldarg 'type'
        callvirt instance bool [System.Runtime]System.Type::get_IsGenericType()
        brfalse IL_end
        ldarg 'type'
        callvirt instance class [System.Runtime]System.Type[] [System.Runtime]System.Type::GetGenericArguments()
        stloc args
        ldarg 'value'
        isinst [System.Runtime]System.Runtime.CompilerServices.ITuple
        stloc 'tuple'
        ldloc 'tuple'
        brfalse IL_end
    IL_fields:
        .try {
            br IL_next_field
        IL_field:
            ldloc args
            ldloc i
            ldelem.ref
            starg 'type'
            ldloc 'tuple'
            ldloc i
            callvirt instance object [System.Runtime]System.Runtime.CompilerServices.ITuple::get_Item(int32)
            starg 'value'
            ldloc i
            ldc.i4.1
            add
            stloc i
            ldarg 'type'
            newobj instance void class [System.Collections]System.Collections.Generic.HashSet`1<class [System.Runtime]System.Type>::.ctor()
            call bool 'std'::'needs_drop'(class [System.Runtime]System.Type, class [System.Collections]System.Collections.Generic.HashSet`1<class [System.Runtime]System.Type>)
            brfalse IL_next_field
            ldarg 'type'
            ldarg 'value'
            call void 'std'::'drop_object'(class [System.Runtime]System.Type, object)
        IL_next_field:
            ldloc i
            ldloc args
            ldlen
            conv.i4
            blt IL_field
            leave IL_end
        } catch [System.Runtime]System.Exception {
            ldloca 'first'
            call void 'std'::'keep_first'(class [System.Runtime]System.Exception, class [System.Runtime]System.Exception&)
            leave IL_fields
        }
    IL_end:
        ldloc 'first'
        call void 'std'::'rethrow'(class [System.Runtime]System.Exception)
        ret
    }

    // 後始末の途中で例外が発生しても、残りの値の後始末をするために、最初の例外を`first`に入れておく
    .method public static hidebysig void 'keep_first'(class [System.Runtime]System.Exception 'error', class [System.Runtime]System.Exception& 'first') cil managed {
        .maxstack 2
        ldarg 'first'
        ldind.ref
        brtrue IL_end
        ldarg 'first'
        ldarg 'error'
        stind.ref
    IL_end:
        ret
    }

    // `keep_first`で入れた例外を、もう一度発生させる。例外がなかった場合は、何もしない
    .method public static hidebysig void 'rethrow'(class [System.Runtime]System.Exception 'first') cil managed aggressiveinlining {
        ldarg 'first'
        brfalse IL_end
        ldarg 'first'
        call void [System.Runtime]System.Runtime.ExceptionServices.ExceptionDispatchInfo::Throw(class [System.Runtime]System.Exception)
    IL_end:
        ret
    }

    // 使い終わった`value`の後始末をする
    .method public static hidebysig void 'drop'<T>(!!T 'value') cil managed {
        ldarga 'value'
        call void 'std'::'drop_at'<!!T>(!!0&)
        ret
    }

    // `place`にある、使い終わった値の後始末をする。
    // 長いリストでもスタックが足りるように、`droppable`の場合は、他の関数を挟まずに呼び出す
    .method public static hidebysig void 'drop_at'<T>(!!T& place) cil managed {
        .maxstack 2
        ldsfld bool class 'drops`1'<!!T>::'needed'
        brfalse IL_end
        ldsfld bool class 'drops`1'<!!T>::'is_droppable'
        brfalse IL_object
        ldarg place
        constrained. !!T
        callvirt instance void 'droppable'::'<drop>'()
        ret
    IL_object:
        ldtoken !!T
        call class [System.Runtime]System.Type [System.Runtime]System.Type::GetTypeFromHandle(valuetype [System.Runtime]System.RuntimeTypeHandle)
        ldarg place
        ldobj !!T
        box !!T
        call void 'std'::'drop_object'(class [System.Runtime]System.Type, object)
    IL_end:
        ret
    }

    // `place`に`value`を入れて、元の値の後始末をする
    .method public static hidebysig void 'store'<T>(!!T& place, !!T 'value') cil managed {
        .maxstack 2
        .locals init (!!T old)
        ldarg place
        ldobj !!T
        stloc old
        ldarg place
        ldarg 'value'
        stobj !!T
        ldloc old
        call void 'std'::'drop'<!!T>(!!0)
        ret
    }

    // `items[index] = value`。元の値の後始末をする
    .method public static hidebysig void 'store_item'<T>(class [System.Collections]System.Collections.Generic.List`1<!!T> items, int32 index, !!T 'value', string location) cil managed {
        .maxstack 3
        .locals init (!!T old)
        // 番号が範囲の外の場合は、`item`で例外が発生するので、先に`value`の後始末をする
        ldarg index
        ldarg items
        callvirt instance int32 class [System.Collections]System.Collections.Generic.List`1<!!T>::get_Count()
        blt.un IL_found
        ldarg 'value'
        call void 'std'::'drop'<!!T>(!!0)
    IL_found:
        ldarg items
        ldarg index
        ldarg location
        call !!0 'std'::'item'<!!T>(class [System.Collections]System.Collections.Generic.List`1<!!0>, int32, string)
        stloc old
        ldarg items
        ldarg index
        ldarg 'value'
        callvirt instance void class [System.Collections]System.Collections.Generic.List`1<!!T>::set_Item(int32, !0)
        ldloc old
        call void 'std'::'drop'<!!T>(!!0)
        ret
    }
    .method public static hidebysig void 'store_item'<T>(!!T[] items, int32 index, !!T 'value', string location) cil managed {
        .maxstack 3
        .locals init (!!T old)
        ldarg index
        ldarg items
        ldlen
        conv.i4
        blt.un IL_found
        ldarg 'value'
        call void 'std'::'drop'<!!T>(!!0)
    IL_found:
        ldarg items
        ldarg index
        ldarg location
        call !!0 'std'::'item'<!!T>(!!0[], int32, string)
        stloc old
        ldarg items
        ldarg index
        ldarg 'value'
        stelem !!T
        ldloc old
        call void 'std'::'drop'<!!T>(!!0)
        ret
    }

    // `Vec`の`truncate`。後始末の途中で例外が発生しても、2回は行わないように、取り除いてから後始末をする
    .method public static hidebysig void 'truncate'<T>(class [System.Collections]System.Collections.Generic.List`1<!!T> items, int32 len) cil managed {
        .maxstack 4
        .locals init (int32 removed, class [System.Collections]System.Collections.Generic.List`1<!!T> rest)
        ldarg items
        callvirt instance int32 class [System.Collections]System.Collections.Generic.List`1<!!T>::get_Count()
        ldarg len
        sub
        stloc removed
        ldloc removed
        ldc.i4.0
        ble IL_end
        ldsfld bool class 'drops`1'<!!T>::'needed'
        brfalse IL_remove
        ldarg items
        ldarg len
        ldloc removed
        callvirt instance class [System.Collections]System.Collections.Generic.List`1<!0> class [System.Collections]System.Collections.Generic.List`1<!!T>::GetRange(int32, int32)
        stloc rest
    IL_remove:
        ldarg items
        ldarg len
        ldloc removed
        callvirt instance void class [System.Collections]System.Collections.Generic.List`1<!!T>::RemoveRange(int32, int32)
        ldloc rest
        brfalse IL_end
        ldloc rest
        ldc.i4.0
        ldc.i4.0
        call void 'std'::'drop_items'<!!T>(class [System.Runtime]System.Collections.Generic.IList`1<!!0>, int32, int32)
    IL_end:
        ret
    }

    // `items`の、`index`番目から後ろの値の後始末をする。末尾の`back`個は残す
    .method public static hidebysig void 'drop_items'<T>(class [System.Runtime]System.Collections.Generic.IList`1<!!T> items, int32 index, int32 back) cil managed {
        .maxstack 3
        .locals init (!!T 'value', class [System.Runtime]System.Exception 'first')
        ldsfld bool class 'drops`1'<!!T>::'needed'
        brfalse IL_end
    IL_items:
        .try {
            br IL_next
        IL_item:
            ldarg items
            ldarg index
            callvirt instance !0 class [System.Runtime]System.Collections.Generic.IList`1<!!T>::get_Item(int32)
            stloc 'value'
            ldarg index
            ldc.i4.1
            add
            starg index
            ldloca 'value'
            call void 'std'::'drop_at'<!!T>(!!0&)
        IL_next:
            ldarg index
            ldarg items
            callvirt instance int32 class [System.Runtime]System.Collections.Generic.ICollection`1<!!T>::get_Count()
            ldarg back
            sub
            blt IL_item
            leave IL_dropped
        } catch [System.Runtime]System.Exception {
            ldloca 'first'
            call void 'std'::'keep_first'(class [System.Runtime]System.Exception, class [System.Runtime]System.Exception&)
            leave IL_items
        }
    IL_dropped:
        ldloc 'first'
        call void 'std'::'rethrow'(class [System.Runtime]System.Exception)
    IL_end:
        ret
    }

    // `Vec`の要素のアドレス
    .method public static hidebysig !!T& 'element'<T>(class [System.Collections]System.Collections.Generic.List`1<!!T> vec, int32 index) cil managed aggressiveinlining {
        .maxstack 2
        .locals init (valuetype [System.Runtime]System.Span`1<!!T> span)
        ldarg vec
        call valuetype [System.Runtime]System.Span`1<!!0> [System.Runtime.InteropServices]System.Runtime.InteropServices.CollectionsMarshal::AsSpan<!!T>(class [System.Collections]System.Collections.Generic.List`1<!!0>)
        stloc span
        ldloca span
        ldarg index
        call instance !0& valuetype [System.Runtime]System.Span`1<!!T>::get_Item(int32)
        ret
    }

    // `f`の結果。例外が発生した場合は、`handler`の結果
    .method public static hidebysig !!T 'catch'<T>(class [System.Runtime]System.Func`1<!!T> f, class [System.Runtime]System.Func`2<class [System.Runtime]System.Exception, !!T> 'handler') cil managed {
        .maxstack 2
        .locals init (!!T 'value', class [System.Runtime]System.Exception 'error')
        .try {
            ldarg f
            callvirt instance !0 class [System.Runtime]System.Func`1<!!T>::Invoke()
            stloc 'value'
            leave IL_end
        } catch [System.Runtime]System.Exception {
            stloc 'error'
            leave IL_caught
        }
    IL_caught:
        ldarg 'handler'
        ldloc 'error'
        callvirt instance !1 class [System.Runtime]System.Func`2<class [System.Runtime]System.Exception, !!T>::Invoke(!0)
        stloc 'value'
    IL_end:
        ldloc 'value'
        ret
    }

    // `text`を書く。発生した例外か、`null`を返す
    .method public static hidebysig class [System.Runtime]System.Exception 'try_write'(class [System.Runtime]System.IO.StreamWriter writer, string text) cil managed {
        .maxstack 2
        .locals init (class [System.Runtime]System.Exception 'error')
        .try {
            ldarg writer
            ldarg text
            callvirt instance void [System.Runtime]System.IO.TextWriter::Write(string)
            leave IL_end
        } catch [System.Runtime]System.Exception {
            stloc 'error'
            leave IL_end
        }
    IL_end:
        ldloc 'error'
        ret
    }

    // `create`の結果を残しておき、2回目からは同じ値を返す。
    // 複数のスレッドが同時に呼び出した場合は、`create`が2回以上動くこともあるが、返す値は同じになる
    .method public static hidebysig !!T 'once'<class T>(class [System.Runtime]System.Func`1<!!T> create) cil managed {
        .maxstack 3
        ldsfld !0 class 'once`1'<!!T>::'value'
        box !!T
        brtrue IL_end
        ldsflda !0 class 'once`1'<!!T>::'value'
        ldarg create
        callvirt instance !0 class [System.Runtime]System.Func`1<!!T>::Invoke()
        ldnull
        unbox.any !!T
        call !!0 [System.Threading]System.Threading.Interlocked::CompareExchange<!!T>(!!0&, !!0, !!0)
        pop
    IL_end:
        ldsfld !0 class 'once`1'<!!T>::'value'
        ret
    }

    // `Box`の中の値のアドレス
    .method public static hidebysig !!T& 'content'<T>(object 'box') cil managed {
        .maxstack 1
        ldarg 'box'
        castclass class 'box`1'<!!T>
        ldflda !0 class 'box`1'<!!T>::'value'
        ret
    }

    // `gate`の錠を掛けている間に、`f`を呼び出した結果。例外が発生した場合も、錠を外す
    .method public static hidebysig !!T 'locked'<T>(object gate, class [System.Runtime]System.Func`1<!!T> f) cil managed {
        .maxstack 2
        .locals init (!!T 'value', bool is_taken)
        .try {
            ldarg gate
            ldloca is_taken
            call void [System.Threading]System.Threading.Monitor::Enter(object, bool&)
            ldarg f
            callvirt instance !0 class [System.Runtime]System.Func`1<!!T>::Invoke()
            stloc 'value'
            leave IL_end
        } finally {
            ldloc is_taken
            brfalse IL_exited
            ldarg gate
            call void [System.Threading]System.Threading.Monitor::Exit(object)
        IL_exited:
            endfinally
        }
    IL_end:
        ldloc 'value'
        ret
    }

    .method public static hidebysig !!T 'zeroed'<T>() cil managed {
        .maxstack 1
        .locals init (!!T)
        ldloc.0
        ret
    }

    .method public static hidebysig object 'into_object'<T>(!!T 'value') cil managed {
        .maxstack 1
        ldarg 'value'
        box !!T
        ret
    }

    .method public static hidebysig !!T 'from_object'<T>(object 'object') cil managed {
        .maxstack 1
        ldarg 'object'
        unbox.any !!T
        ret
    }

    .method public static hidebysig bool 'is_object_of'<T>(object 'object') cil managed {
        .maxstack 2
        ldarg 'object'
        isinst !!T
        ldnull
        cgt.un
        ret
    }

    .method public static hidebysig class [System.Runtime]System.Type 'type_of'<T>() cil managed {
        .maxstack 1
        ldtoken !!T
        call class [System.Runtime]System.Type [System.Runtime]System.Type::GetTypeFromHandle(valuetype [System.Runtime]System.RuntimeTypeHandle)
        ret
    }
}
