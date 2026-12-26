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

.class public auto ansi sealed 'std' extends [System.Runtime]System.Object {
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
}
