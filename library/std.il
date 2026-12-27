// 標準ライブラリのうち、Adelieではまだ書けないもの。
// コンパイラに埋め込まれ、コンパイル時に`adelie_std.dll`として出力される

.assembly extern System.Runtime {}
.assembly extern System.Collections {}
.assembly extern System.Runtime.InteropServices {}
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

// `Box`の中身。型引数を指定せずに使うためにある
.class interface public abstract auto ansi 'boxed' {
    .method public hidebysig newslot abstract virtual instance object '<content>'() cil managed {}
}

// `Box`。.NETのクラスとして使う場合は、中身の値と同じように表示したり比較したりする
.class public auto ansi sealed beforefieldinit 'box`1'<T> extends [System.Runtime]System.Object implements 'boxed' {
    .field public !T 'value'
    .method public hidebysig specialname rtspecialname instance void .ctor(!T 'value') cil managed {
        ldarg.0
        call instance void [System.Runtime]System.Object::.ctor()
        ldarg.0
        ldarg 'value'
        stfld !0 class 'box`1'<!T>::'value'
        ret
    }
    .method public hidebysig newslot virtual final instance object '<content>'() cil managed {
        ldarg.0
        ldfld !0 class 'box`1'<!T>::'value'
        box !T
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

// `Drop`を実装しているか、後始末が必要な値をフィールドに持つ、構造体と`enum`。
// プログラムの型には、名前に`<`を含む関数はないので、同じ名前にならない
.class interface public abstract auto ansi 'droppable' {
    // `Drop`の`drop`を呼び出した後で、フィールドの後始末をする
    .method public hidebysig newslot abstract virtual instance void '<drop>'() cil managed {}
    // フィールドの後始末が必要なくても、`<drop>`を呼び出す必要があるか
    .method public hidebysig newslot abstract virtual instance bool '<has drop>'() cil managed {}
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

// `T`型の値の後始末が必要か。型ごとに1回だけ調べる
.class public abstract auto ansi sealed beforefieldinit 'drops`1'<T> extends [System.Runtime]System.Object {
    .field public static initonly bool 'needed'
    .method private hidebysig specialname rtspecialname static void .cctor() cil managed {
        .maxstack 2
        ldtoken !T
        call class [System.Runtime]System.Type [System.Runtime]System.Type::GetTypeFromHandle(valuetype [System.Runtime]System.RuntimeTypeHandle)
        newobj instance void class [System.Collections]System.Collections.Generic.HashSet`1<class [System.Runtime]System.Type>::.ctor()
        call bool 'std'::'needs_drop'(class [System.Runtime]System.Type, class [System.Collections]System.Collections.Generic.HashSet`1<class [System.Runtime]System.Type>)
        stsfld bool class 'drops`1'<!T>::'needed'
        ret
    }
}

.class public auto ansi sealed 'std' extends [System.Runtime]System.Object {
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
        // `Vec`、`Box`、タプル
        ldarg 'type'
        callvirt instance class [System.Runtime]System.Type [System.Runtime]System.Type::GetGenericTypeDefinition()
        stloc definition
        ldloc definition
        ldtoken [System.Collections]System.Collections.Generic.List`1
        call class [System.Runtime]System.Type [System.Runtime]System.Type::GetTypeFromHandle(valuetype [System.Runtime]System.RuntimeTypeHandle)
        beq IL_container
        ldloc definition
        ldtoken 'box`1'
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
        .maxstack 3
        .locals init (class [System.Runtime]System.Collections.IList items, class [System.Runtime]System.Runtime.CompilerServices.ITuple 'tuple', class [System.Runtime]System.Type[] args, int32 i)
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
        br IL_next_item
    IL_item:
        ldarg 'type'
        ldloc items
        ldloc i
        callvirt instance object [System.Runtime]System.Collections.IList::get_Item(int32)
        call void 'std'::'drop_object'(class [System.Runtime]System.Type, object)
        ldloc i
        ldc.i4.1
        add
        stloc i
    IL_next_item:
        ldloc i
        ldloc items
        callvirt instance int32 [System.Runtime]System.Collections.ICollection::get_Count()
        blt IL_item
        ret
    IL_not_list:
        ldarg 'type'
        callvirt instance bool [System.Runtime]System.Type::get_IsGenericType()
        brfalse IL_end
        ldarg 'type'
        callvirt instance class [System.Runtime]System.Type[] [System.Runtime]System.Type::GetGenericArguments()
        stloc args
        ldarg 'value'
        isinst 'boxed'
        brfalse IL_not_box
        ldloc args
        ldc.i4.0
        ldelem.ref
        ldarg 'value'
        castclass 'boxed'
        callvirt instance object 'boxed'::'<content>'()
        call void 'std'::'drop_object'(class [System.Runtime]System.Type, object)
        ret
    IL_not_box:
        ldarg 'value'
        isinst [System.Runtime]System.Runtime.CompilerServices.ITuple
        stloc 'tuple'
        ldloc 'tuple'
        brfalse IL_end
        br IL_next_field
    IL_field:
        ldloc args
        ldloc i
        ldelem.ref
        newobj instance void class [System.Collections]System.Collections.Generic.HashSet`1<class [System.Runtime]System.Type>::.ctor()
        call bool 'std'::'needs_drop'(class [System.Runtime]System.Type, class [System.Collections]System.Collections.Generic.HashSet`1<class [System.Runtime]System.Type>)
        brfalse IL_dropped
        ldloc args
        ldloc i
        ldelem.ref
        ldloc 'tuple'
        ldloc i
        callvirt instance object [System.Runtime]System.Runtime.CompilerServices.ITuple::get_Item(int32)
        call void 'std'::'drop_object'(class [System.Runtime]System.Type, object)
    IL_dropped:
        ldloc i
        ldc.i4.1
        add
        stloc i
    IL_next_field:
        ldloc i
        ldloc args
        ldlen
        conv.i4
        blt IL_field
    IL_end:
        ret
    }

    // 使い終わった`value`の後始末をする
    .method public static hidebysig void 'drop'<T>(!!T 'value') cil managed {
        .maxstack 2
        ldsfld bool class 'drops`1'<!!T>::'needed'
        brfalse IL_end
        ldtoken !!T
        call class [System.Runtime]System.Type [System.Runtime]System.Type::GetTypeFromHandle(valuetype [System.Runtime]System.RuntimeTypeHandle)
        ldarg 'value'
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

    // `items[index] = value`
    .method public static hidebysig void 'store_item'<T>(class [System.Collections]System.Collections.Generic.List`1<!!T> items, int32 index, !!T 'value') cil managed {
        .maxstack 3
        .locals init (!!T old)
        ldarg items
        ldarg index
        callvirt instance !0 class [System.Collections]System.Collections.Generic.List`1<!!T>::get_Item(int32)
        stloc old
        ldarg items
        ldarg index
        ldarg 'value'
        callvirt instance void class [System.Collections]System.Collections.Generic.List`1<!!T>::set_Item(int32, !0)
        ldloc old
        call void 'std'::'drop'<!!T>(!!0)
        ret
    }
    .method public static hidebysig void 'store_item'<T>(!!T[] items, int32 index, !!T 'value') cil managed {
        .maxstack 3
        .locals init (!!T old)
        ldarg items
        ldarg index
        ldelem !!T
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
        call void 'std'::'drop_rest'<!!T>(class [System.Runtime]System.Collections.Generic.IList`1<!!0>, int32)
    IL_end:
        ret
    }

    // `items`の、`index`番目から後ろの値の後始末をする
    .method public static hidebysig void 'drop_rest'<T>(class [System.Runtime]System.Collections.Generic.IList`1<!!T> items, int32 index) cil managed {
        .maxstack 2
        ldsfld bool class 'drops`1'<!!T>::'needed'
        brfalse IL_end
        br IL_next
    IL_item:
        ldarg items
        ldarg index
        callvirt instance !0 class [System.Runtime]System.Collections.Generic.IList`1<!!T>::get_Item(int32)
        call void 'std'::'drop'<!!T>(!!0)
        ldarg index
        ldc.i4.1
        add
        starg index
    IL_next:
        ldarg index
        ldarg items
        callvirt instance int32 class [System.Runtime]System.Collections.Generic.ICollection`1<!!T>::get_Count()
        blt IL_item
    IL_end:
        ret
    }

    // `Vec`の要素のアドレス
    .method public static hidebysig !!T& 'element'<T>(class [System.Collections]System.Collections.Generic.List`1<!!T> vec, int32 index) cil managed {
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
}
