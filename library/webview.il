// `std::webview`が使う、WebView2の呼び出し。`std.il`に続けて、同じアセンブリにする
//
// WebView2の関数は、COMのインターフェイスにある。COMでは、関数を名前ではなく順番で区別するので、
// 使わない関数も、`slot`と番号を付けた名前で宣言する。最後に使う関数より後にあるものは、宣言しなくてもよい

// `ICoreWebView2Environment`
.class interface private abstract auto ansi import 'webview.environment' {
    .custom instance void [System.Runtime]System.Runtime.InteropServices.GuidAttribute::.ctor(string) = { string('B96D755E-0319-4E92-A296-23436F46A1FC') }
    .custom instance void [System.Runtime.InteropServices]System.Runtime.InteropServices.InterfaceTypeAttribute::.ctor(valuetype [System.Runtime.InteropServices]System.Runtime.InteropServices.ComInterfaceType) = { int32(1) }
    .method public hidebysig newslot abstract virtual instance int32 'create_controller'(native int 'window', class 'webview.controller_handler' 'handler') cil managed preservesig {}
    .method public hidebysig newslot abstract virtual instance native int 'create_response'(native int 'content', int32 'status', string marshal(lpwstr) 'reason', string marshal(lpwstr) 'headers') cil managed {}
}

// `ICoreWebView2Controller`
.class interface private abstract auto ansi import 'webview.controller' {
    .custom instance void [System.Runtime]System.Runtime.InteropServices.GuidAttribute::.ctor(string) = { string('4D00C0D1-9434-4EB6-8078-8697A560334F') }
    .custom instance void [System.Runtime.InteropServices]System.Runtime.InteropServices.InterfaceTypeAttribute::.ctor(valuetype [System.Runtime.InteropServices]System.Runtime.InteropServices.ComInterfaceType) = { int32(1) }
    .method public hidebysig newslot abstract virtual instance void 'slot3'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot4'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot5'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'set_bounds'(valuetype 'webview.rect' 'bounds') cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot7'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot8'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot9'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot10'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot11'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'move_focus'(int32 'reason') cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot13'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot14'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot15'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot16'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot17'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot18'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot19'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot20'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot21'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot22'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'notify_moved'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'close'() cil managed {}
    .method public hidebysig newslot abstract virtual instance class 'webview.page' 'get_page'() cil managed {}
}

// `ICoreWebView2`。`add_`で始まる関数は、イベントを取り消すための値を返す
.class interface private abstract auto ansi import 'webview.page' {
    .custom instance void [System.Runtime]System.Runtime.InteropServices.GuidAttribute::.ctor(string) = { string('76ECEACB-0462-4D94-AC83-423A6793775E') }
    .custom instance void [System.Runtime.InteropServices]System.Runtime.InteropServices.InterfaceTypeAttribute::.ctor(valuetype [System.Runtime.InteropServices]System.Runtime.InteropServices.ComInterfaceType) = { int32(1) }
    .method public hidebysig newslot abstract virtual instance class 'webview.settings' 'get_settings'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot4'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'navigate'(string marshal(lpwstr) 'url') cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot6'() cil managed {}
    .method public hidebysig newslot abstract virtual instance int64 'add_navigation_starting'(class 'webview.navigation_handler' 'handler') cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot8'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot9'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot10'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot11'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot12'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot13'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot14'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot15'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot16'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot17'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot18'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot19'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot20'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot21'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot22'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot23'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot24'() cil managed {}
    .method public hidebysig newslot abstract virtual instance int64 'add_process_failed'(class 'webview.failure_handler' 'handler') cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot26'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'add_script'(string marshal(lpwstr) 'script', native int 'handler') cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot28'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot29'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot30'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'reload'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot32'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'post_string'(string marshal(lpwstr) 'text') cil managed {}
    .method public hidebysig newslot abstract virtual instance int64 'add_message_received'(class 'webview.message_handler' 'handler') cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot35'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot36'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot37'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot38'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot39'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot40'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot41'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot42'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot43'() cil managed {}
    .method public hidebysig newslot abstract virtual instance int64 'add_new_window_requested'(class 'webview.new_window_handler' 'handler') cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot45'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot46'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot47'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot48'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot49'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot50'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot51'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot52'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot53'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot54'() cil managed {}
    .method public hidebysig newslot abstract virtual instance int64 'add_resource_requested'(class 'webview.resource_handler' 'handler') cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot56'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'add_resource_filter'(string marshal(lpwstr) 'url', int32 'context') cil managed {}
}

// `ICoreWebView2Settings`
.class interface private abstract auto ansi import 'webview.settings' {
    .custom instance void [System.Runtime]System.Runtime.InteropServices.GuidAttribute::.ctor(string) = { string('E562E4F0-D7FA-43AC-8D71-C05150499F00') }
    .custom instance void [System.Runtime.InteropServices]System.Runtime.InteropServices.InterfaceTypeAttribute::.ctor(valuetype [System.Runtime.InteropServices]System.Runtime.InteropServices.ComInterfaceType) = { int32(1) }
    .method public hidebysig newslot abstract virtual instance void 'slot3'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot4'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot5'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot6'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot7'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot8'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot9'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'set_status_bar'(int32 'is_enabled') cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot11'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'set_dev_tools'(int32 'is_enabled') cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot13'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot14'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot15'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'set_host_objects'(int32 'is_allowed') cil managed {}
}

// `ICoreWebView2NavigationStartingEventArgs`
.class interface private abstract auto ansi import 'webview.navigation' {
    .custom instance void [System.Runtime]System.Runtime.InteropServices.GuidAttribute::.ctor(string) = { string('5B495469-E119-438A-9B18-7604F25F2E49') }
    .custom instance void [System.Runtime.InteropServices]System.Runtime.InteropServices.InterfaceTypeAttribute::.ctor(valuetype [System.Runtime.InteropServices]System.Runtime.InteropServices.ComInterfaceType) = { int32(1) }
    .method public hidebysig newslot abstract virtual instance string marshal(lpwstr) 'get_url'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot4'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot5'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot6'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot7'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'set_cancel'(int32 'is_cancelled') cil managed {}
}

// `ICoreWebView2NewWindowRequestedEventArgs`
.class interface private abstract auto ansi import 'webview.new_window' {
    .custom instance void [System.Runtime]System.Runtime.InteropServices.GuidAttribute::.ctor(string) = { string('34ACB11C-FC37-4418-9132-F9C21D1EAFB9') }
    .custom instance void [System.Runtime.InteropServices]System.Runtime.InteropServices.InterfaceTypeAttribute::.ctor(valuetype [System.Runtime.InteropServices]System.Runtime.InteropServices.ComInterfaceType) = { int32(1) }
    .method public hidebysig newslot abstract virtual instance void 'slot3'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot4'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot5'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'set_handled'(int32 'is_handled') cil managed {}
}

// `ICoreWebView2WebMessageReceivedEventArgs`
.class interface private abstract auto ansi import 'webview.message' {
    .custom instance void [System.Runtime]System.Runtime.InteropServices.GuidAttribute::.ctor(string) = { string('0F99A40C-E962-4207-9E92-E3D542EFF849') }
    .custom instance void [System.Runtime.InteropServices]System.Runtime.InteropServices.InterfaceTypeAttribute::.ctor(valuetype [System.Runtime.InteropServices]System.Runtime.InteropServices.ComInterfaceType) = { int32(1) }
    .method public hidebysig newslot abstract virtual instance string marshal(lpwstr) 'get_source'() cil managed {}
    .method public hidebysig newslot abstract virtual instance string marshal(lpwstr) 'get_json'() cil managed {}
}

// `ICoreWebView2WebResourceRequestedEventArgs`
.class interface private abstract auto ansi import 'webview.resource' {
    .custom instance void [System.Runtime]System.Runtime.InteropServices.GuidAttribute::.ctor(string) = { string('453E667F-12C7-49D4-BE6D-DDBE7956F57A') }
    .custom instance void [System.Runtime.InteropServices]System.Runtime.InteropServices.InterfaceTypeAttribute::.ctor(valuetype [System.Runtime.InteropServices]System.Runtime.InteropServices.ComInterfaceType) = { int32(1) }
    .method public hidebysig newslot abstract virtual instance class 'webview.request' 'get_request'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'slot4'() cil managed {}
    .method public hidebysig newslot abstract virtual instance void 'set_response'(native int 'response') cil managed {}
}

// `ICoreWebView2WebResourceRequest`
.class interface private abstract auto ansi import 'webview.request' {
    .custom instance void [System.Runtime]System.Runtime.InteropServices.GuidAttribute::.ctor(string) = { string('97055CD4-512C-4264-8B5F-E3F446CEA6A5') }
    .custom instance void [System.Runtime.InteropServices]System.Runtime.InteropServices.InterfaceTypeAttribute::.ctor(valuetype [System.Runtime.InteropServices]System.Runtime.InteropServices.ComInterfaceType) = { int32(1) }
    .method public hidebysig newslot abstract virtual instance string marshal(lpwstr) 'get_url'() cil managed {}
}

// `ICoreWebView2ProcessFailedEventArgs`
.class interface private abstract auto ansi import 'webview.failure' {
    .custom instance void [System.Runtime]System.Runtime.InteropServices.GuidAttribute::.ctor(string) = { string('8155A9A4-1474-4A86-8CAE-151B0FA6B8CA') }
    .custom instance void [System.Runtime.InteropServices]System.Runtime.InteropServices.InterfaceTypeAttribute::.ctor(valuetype [System.Runtime.InteropServices]System.Runtime.InteropServices.ComInterfaceType) = { int32(1) }
    .method public hidebysig newslot abstract virtual instance int32 'get_kind'() cil managed {}
}

// `ICoreWebView2CreateCoreWebView2EnvironmentCompletedHandler`
.class interface private abstract auto ansi import 'webview.environment_handler' {
    .custom instance void [System.Runtime]System.Runtime.InteropServices.GuidAttribute::.ctor(string) = { string('4E8A3389-C9D8-4BD2-B6B5-124FEE6CC14D') }
    .custom instance void [System.Runtime.InteropServices]System.Runtime.InteropServices.InterfaceTypeAttribute::.ctor(valuetype [System.Runtime.InteropServices]System.Runtime.InteropServices.ComInterfaceType) = { int32(1) }
    .method public hidebysig newslot abstract virtual instance void 'Invoke'(int32 'error', class 'webview.environment' 'environment') cil managed {}
}

// `ICoreWebView2CreateCoreWebView2ControllerCompletedHandler`
.class interface private abstract auto ansi import 'webview.controller_handler' {
    .custom instance void [System.Runtime]System.Runtime.InteropServices.GuidAttribute::.ctor(string) = { string('6C4819F3-C9B7-4260-8127-C9F5BDE7F68C') }
    .custom instance void [System.Runtime.InteropServices]System.Runtime.InteropServices.InterfaceTypeAttribute::.ctor(valuetype [System.Runtime.InteropServices]System.Runtime.InteropServices.ComInterfaceType) = { int32(1) }
    .method public hidebysig newslot abstract virtual instance void 'Invoke'(int32 'error', class 'webview.controller' 'controller') cil managed {}
}

// `ICoreWebView2NavigationStartingEventHandler`
.class interface private abstract auto ansi import 'webview.navigation_handler' {
    .custom instance void [System.Runtime]System.Runtime.InteropServices.GuidAttribute::.ctor(string) = { string('9ADBE429-F36D-432B-9DDC-F8881FBD76E3') }
    .custom instance void [System.Runtime.InteropServices]System.Runtime.InteropServices.InterfaceTypeAttribute::.ctor(valuetype [System.Runtime.InteropServices]System.Runtime.InteropServices.ComInterfaceType) = { int32(1) }
    .method public hidebysig newslot abstract virtual instance void 'Invoke'(class 'webview.page' 'page', class 'webview.navigation' 'args') cil managed {}
}

// `ICoreWebView2NewWindowRequestedEventHandler`
.class interface private abstract auto ansi import 'webview.new_window_handler' {
    .custom instance void [System.Runtime]System.Runtime.InteropServices.GuidAttribute::.ctor(string) = { string('D4C185FE-C81C-4989-97AF-2D3FA7AB5651') }
    .custom instance void [System.Runtime.InteropServices]System.Runtime.InteropServices.InterfaceTypeAttribute::.ctor(valuetype [System.Runtime.InteropServices]System.Runtime.InteropServices.ComInterfaceType) = { int32(1) }
    .method public hidebysig newslot abstract virtual instance void 'Invoke'(class 'webview.page' 'page', class 'webview.new_window' 'args') cil managed {}
}

// `ICoreWebView2WebMessageReceivedEventHandler`
.class interface private abstract auto ansi import 'webview.message_handler' {
    .custom instance void [System.Runtime]System.Runtime.InteropServices.GuidAttribute::.ctor(string) = { string('57213F19-00E6-49FA-8E07-898EA01ECBD2') }
    .custom instance void [System.Runtime.InteropServices]System.Runtime.InteropServices.InterfaceTypeAttribute::.ctor(valuetype [System.Runtime.InteropServices]System.Runtime.InteropServices.ComInterfaceType) = { int32(1) }
    .method public hidebysig newslot abstract virtual instance void 'Invoke'(class 'webview.page' 'page', class 'webview.message' 'args') cil managed {}
}

// `ICoreWebView2WebResourceRequestedEventHandler`
.class interface private abstract auto ansi import 'webview.resource_handler' {
    .custom instance void [System.Runtime]System.Runtime.InteropServices.GuidAttribute::.ctor(string) = { string('AB00B74C-15F1-4646-80E8-E76341D25D71') }
    .custom instance void [System.Runtime.InteropServices]System.Runtime.InteropServices.InterfaceTypeAttribute::.ctor(valuetype [System.Runtime.InteropServices]System.Runtime.InteropServices.ComInterfaceType) = { int32(1) }
    .method public hidebysig newslot abstract virtual instance void 'Invoke'(class 'webview.page' 'page', class 'webview.resource' 'args') cil managed {}
}

// `ICoreWebView2ProcessFailedEventHandler`
.class interface private abstract auto ansi import 'webview.failure_handler' {
    .custom instance void [System.Runtime]System.Runtime.InteropServices.GuidAttribute::.ctor(string) = { string('79E0AEA4-990B-42D9-AA1D-0FCC2E5BC7F1') }
    .custom instance void [System.Runtime.InteropServices]System.Runtime.InteropServices.InterfaceTypeAttribute::.ctor(valuetype [System.Runtime.InteropServices]System.Runtime.InteropServices.ComInterfaceType) = { int32(1) }
    .method public hidebysig newslot abstract virtual instance void 'Invoke'(class 'webview.page' 'page', class 'webview.failure' 'args') cil managed {}
}

// `RECT`
.class private sequential ansi sealed beforefieldinit 'webview.rect' extends [System.Runtime]System.ValueType {
    .field public int32 'left'
    .field public int32 'top'
    .field public int32 'right'
    .field public int32 'bottom'
}

// `EmbeddedBrowserWebView.dll`の`CreateWebViewEnvironmentWithOptionsInternal`。
// 公開されていない関数だが、公式の`WebView2Loader.dll`も、これを呼び出している
.class private auto ansi sealed 'webview.start' extends [System.Runtime]System.MulticastDelegate {
    .custom instance void [System.Runtime.InteropServices]System.Runtime.InteropServices.UnmanagedFunctionPointerAttribute::.ctor(valuetype [System.Runtime.InteropServices]System.Runtime.InteropServices.CallingConvention) = { int32(3) }
    .method public hidebysig specialname rtspecialname instance void .ctor(object 'object', native int 'method') runtime managed {}
    .method public hidebysig newslot virtual instance int32 'Invoke'(bool marshal(unsigned int8) 'checks_running_instance', int32 'runtime_type', string marshal(lpwstr) 'data', native int 'options', class 'webview.environment_handler' 'handler') runtime managed {}
}

// 1つのページと、そのイベントを受け取る関数。
// WebView2は、イベントを受け取る関数で発生した例外を無視するので、`std::webview`のクロージャは、例外を発生させない
.class public auto ansi sealed beforefieldinit 'webview' extends [System.Runtime]System.Object
    implements 'webview.environment_handler', 'webview.controller_handler', 'webview.navigation_handler', 'webview.new_window_handler', 'webview.message_handler', 'webview.resource_handler', 'webview.failure_handler' {
    .field assembly native int 'window'
    // 開始した時は0、失敗した時はエラーの番号を渡す
    .field assembly class [System.Runtime]System.Func`2<int32, valuetype [System.Runtime]System.ValueTuple> 'started'
    // URLを渡すと、移動してもよいかを返す
    .field assembly class [System.Runtime]System.Func`2<string, bool> 'can_navigate'
    // 送信元のURLと、JSON
    .field assembly class [System.Runtime]System.Func`3<string, string, valuetype [System.Runtime]System.ValueTuple> 'message'
    // URLと、`webview_respond`に渡す値
    .field assembly class [System.Runtime]System.Func`3<string, object, valuetype [System.Runtime]System.ValueTuple> 'request'
    // 異常終了したプロセスの種類
    .field assembly class [System.Runtime]System.Func`2<int32, valuetype [System.Runtime]System.ValueTuple> 'failed'
    .field assembly class 'webview.environment' 'environment'
    .field assembly class 'webview.controller' 'controller'
    .field assembly class 'webview.page' 'page'
    .method public hidebysig specialname rtspecialname instance void .ctor() cil managed {
        ldarg.0
        call instance void [System.Runtime]System.Object::.ctor()
        ret
    }

    .method public hidebysig newslot virtual final instance void 'Invoke'(int32 'error', class 'webview.environment' 'environment') cil managed {
        .maxstack 3
        ldarg 'error'
        ldc.i4.0
        blt IL_failed
        ldarg.0
        ldarg 'environment'
        stfld class 'webview.environment' 'webview'::'environment'
        ldarg 'environment'
        ldarg.0
        ldfld native int 'webview'::'window'
        ldarg.0
        callvirt instance int32 'webview.environment'::'create_controller'(native int, class 'webview.controller_handler')
        starg 'error'
        ldarg 'error'
        ldc.i4.0
        bge IL_end
    IL_failed:
        ldarg.0
        ldfld class [System.Runtime]System.Func`2<int32, valuetype [System.Runtime]System.ValueTuple> 'webview'::'started'
        ldarg 'error'
        callvirt instance !1 class [System.Runtime]System.Func`2<int32, valuetype [System.Runtime]System.ValueTuple>::Invoke(!0)
        pop
    IL_end:
        ret
    }

    .method public hidebysig newslot virtual final instance void 'Invoke'(int32 'error', class 'webview.controller' 'controller') cil managed {
        .maxstack 2
        ldarg.0
        ldarg 'controller'
        stfld class 'webview.controller' 'webview'::'controller'
        ldarg.0
        ldfld class [System.Runtime]System.Func`2<int32, valuetype [System.Runtime]System.ValueTuple> 'webview'::'started'
        ldarg 'error'
        callvirt instance !1 class [System.Runtime]System.Func`2<int32, valuetype [System.Runtime]System.ValueTuple>::Invoke(!0)
        pop
        ret
    }

    .method public hidebysig newslot virtual final instance void 'Invoke'(class 'webview.page' 'page', class 'webview.navigation' 'args') cil managed {
        .maxstack 2
        ldarg.0
        ldfld class [System.Runtime]System.Func`2<string, bool> 'webview'::'can_navigate'
        ldarg 'args'
        callvirt instance string 'webview.navigation'::'get_url'()
        callvirt instance !1 class [System.Runtime]System.Func`2<string, bool>::Invoke(!0)
        brtrue IL_end
        ldarg 'args'
        ldc.i4.1
        callvirt instance void 'webview.navigation'::'set_cancel'(int32)
    IL_end:
        ret
    }

    // 新しいウィンドウは開かない
    .method public hidebysig newslot virtual final instance void 'Invoke'(class 'webview.page' 'page', class 'webview.new_window' 'args') cil managed {
        .maxstack 2
        ldarg 'args'
        ldc.i4.1
        callvirt instance void 'webview.new_window'::'set_handled'(int32)
        ret
    }

    .method public hidebysig newslot virtual final instance void 'Invoke'(class 'webview.page' 'page', class 'webview.message' 'args') cil managed {
        .maxstack 3
        ldarg.0
        ldfld class [System.Runtime]System.Func`3<string, string, valuetype [System.Runtime]System.ValueTuple> 'webview'::'message'
        ldarg 'args'
        callvirt instance string 'webview.message'::'get_source'()
        ldarg 'args'
        callvirt instance string 'webview.message'::'get_json'()
        callvirt instance !2 class [System.Runtime]System.Func`3<string, string, valuetype [System.Runtime]System.ValueTuple>::Invoke(!0, !1)
        pop
        ret
    }

    .method public hidebysig newslot virtual final instance void 'Invoke'(class 'webview.page' 'page', class 'webview.resource' 'args') cil managed {
        .maxstack 3
        ldarg.0
        ldfld class [System.Runtime]System.Func`3<string, object, valuetype [System.Runtime]System.ValueTuple> 'webview'::'request'
        ldarg 'args'
        callvirt instance class 'webview.request' 'webview.resource'::'get_request'()
        callvirt instance string 'webview.request'::'get_url'()
        ldarg 'args'
        callvirt instance !2 class [System.Runtime]System.Func`3<string, object, valuetype [System.Runtime]System.ValueTuple>::Invoke(!0, !1)
        pop
        ret
    }

    .method public hidebysig newslot virtual final instance void 'Invoke'(class 'webview.page' 'page', class 'webview.failure' 'args') cil managed {
        .maxstack 2
        ldarg.0
        ldfld class [System.Runtime]System.Func`2<int32, valuetype [System.Runtime]System.ValueTuple> 'webview'::'failed'
        ldarg 'args'
        callvirt instance int32 'webview.failure'::'get_kind'()
        callvirt instance !1 class [System.Runtime]System.Func`2<int32, valuetype [System.Runtime]System.ValueTuple>::Invoke(!0)
        pop
        ret
    }
}

// `std::webview`の`native`モジュールにある関数の本体。`view`は、`webview`クラスの値
.class public auto ansi sealed 'std' extends [System.Runtime]System.Object {
    .method private static hidebysig pinvokeimpl("shlwapi.dll" winapi) native int 'SHCreateMemStream'(unsigned int8& 'data', int32 'size') cil managed preservesig {}

    .method public static hidebysig object 'webview_new'() cil managed {
        newobj instance void 'webview'::.ctor()
        ret
    }

    // `window`の中で、WebView2を開始する。`entry`は、`CreateWebViewEnvironmentWithOptionsInternal`のアドレス
    .method public static hidebysig int32 'webview_start'(object 'view', native int 'entry', string 'data', native int 'window', class [System.Runtime]System.Func`2<int32, valuetype [System.Runtime]System.ValueTuple> 'started') cil managed {
        .maxstack 6
        .locals init (class 'webview' self)
        ldarg 'view'
        castclass 'webview'
        stloc self
        ldloc self
        ldarg 'window'
        stfld native int 'webview'::'window'
        ldloc self
        ldarg 'started'
        stfld class [System.Runtime]System.Func`2<int32, valuetype [System.Runtime]System.ValueTuple> 'webview'::'started'
        ldarg 'entry'
        call !!0 [System.Runtime.InteropServices]System.Runtime.InteropServices.Marshal::GetDelegateForFunctionPointer<class 'webview.start'>(native int)
        ldc.i4.1
        ldc.i4.0
        ldarg 'data'
        ldc.i4.0
        conv.i
        ldloc self
        callvirt instance int32 'webview.start'::'Invoke'(bool, int32, string, native int, class 'webview.environment_handler')
        ret
    }

    // `url`のページを開く。`script`は、ページのスクリプトより先に実行する。`filter`に合うURLは、`request`が応答する
    .method public static hidebysig void 'webview_open'(object 'view', string 'url', string 'script', string 'filter', bool 'has_dev_tools', class [System.Runtime]System.Func`2<string, bool> 'can_navigate', class [System.Runtime]System.Func`3<string, string, valuetype [System.Runtime]System.ValueTuple> 'message', class [System.Runtime]System.Func`3<string, object, valuetype [System.Runtime]System.ValueTuple> 'request', class [System.Runtime]System.Func`2<int32, valuetype [System.Runtime]System.ValueTuple> 'failed') cil managed {
        .maxstack 3
        .locals init (class 'webview' self, class 'webview.page' page, class 'webview.settings' settings)
        ldarg 'view'
        castclass 'webview'
        stloc self
        ldloc self
        ldarg 'can_navigate'
        stfld class [System.Runtime]System.Func`2<string, bool> 'webview'::'can_navigate'
        ldloc self
        ldarg 'message'
        stfld class [System.Runtime]System.Func`3<string, string, valuetype [System.Runtime]System.ValueTuple> 'webview'::'message'
        ldloc self
        ldarg 'request'
        stfld class [System.Runtime]System.Func`3<string, object, valuetype [System.Runtime]System.ValueTuple> 'webview'::'request'
        ldloc self
        ldarg 'failed'
        stfld class [System.Runtime]System.Func`2<int32, valuetype [System.Runtime]System.ValueTuple> 'webview'::'failed'
        ldloc self
        ldfld class 'webview.controller' 'webview'::'controller'
        callvirt instance class 'webview.page' 'webview.controller'::'get_page'()
        stloc page
        ldloc self
        ldloc page
        stfld class 'webview.page' 'webview'::'page'

        ldloc page
        callvirt instance class 'webview.settings' 'webview.page'::'get_settings'()
        stloc settings
        ldloc settings
        ldc.i4.0
        callvirt instance void 'webview.settings'::'set_status_bar'(int32)
        ldloc settings
        ldc.i4.0
        callvirt instance void 'webview.settings'::'set_host_objects'(int32)
        ldloc settings
        ldarg 'has_dev_tools'
        callvirt instance void 'webview.settings'::'set_dev_tools'(int32)

        ldloc page
        ldloc self
        callvirt instance int64 'webview.page'::'add_navigation_starting'(class 'webview.navigation_handler')
        pop
        ldloc page
        ldloc self
        callvirt instance int64 'webview.page'::'add_new_window_requested'(class 'webview.new_window_handler')
        pop
        ldloc page
        ldloc self
        callvirt instance int64 'webview.page'::'add_message_received'(class 'webview.message_handler')
        pop
        ldloc page
        ldloc self
        callvirt instance int64 'webview.page'::'add_resource_requested'(class 'webview.resource_handler')
        pop
        ldloc page
        ldloc self
        callvirt instance int64 'webview.page'::'add_process_failed'(class 'webview.failure_handler')
        pop
        // 0は、全ての種類
        ldloc page
        ldarg 'filter'
        ldc.i4.0
        callvirt instance void 'webview.page'::'add_resource_filter'(string, int32)
        ldloc page
        ldarg 'script'
        ldc.i4.0
        conv.i
        callvirt instance void 'webview.page'::'add_script'(string, native int)
        ldloc page
        ldarg 'url'
        callvirt instance void 'webview.page'::'navigate'(string)
        ret
    }

    // `request`に応答する
    .method public static hidebysig void 'webview_respond'(object 'view', object 'request', int32 'status', string 'reason', string 'headers', class [System.Collections]System.Collections.Generic.List`1<unsigned int8> body) cil managed {
        .maxstack 5
        .locals init (native int content, native int response, valuetype [System.Runtime]System.Span`1<unsigned int8> bytes)
        .try {
            ldarg body
            call valuetype [System.Runtime]System.Span`1<!!0> [System.Runtime.InteropServices]System.Runtime.InteropServices.CollectionsMarshal::AsSpan<unsigned int8>(class [System.Collections]System.Collections.Generic.List`1<!!0>)
            stloc bytes
            ldloca bytes
            call instance !0& valuetype [System.Runtime]System.Span`1<unsigned int8>::GetPinnableReference()
            ldarg body
            callvirt instance int32 class [System.Collections]System.Collections.Generic.List`1<unsigned int8>::get_Count()
            call native int 'std'::'SHCreateMemStream'(unsigned int8&, int32)
            stloc content
            ldloc content
            brtrue IL_created
            newobj instance void [System.Runtime]System.OutOfMemoryException::.ctor()
            throw
        IL_created:
            ldarg 'view'
            castclass 'webview'
            ldfld class 'webview.environment' 'webview'::'environment'
            ldloc content
            ldarg 'status'
            ldarg 'reason'
            ldarg 'headers'
            callvirt instance native int 'webview.environment'::'create_response'(native int, int32, string, string)
            stloc response
            ldarg 'request'
            castclass 'webview.resource'
            ldloc response
            callvirt instance void 'webview.resource'::'set_response'(native int)
            leave IL_end
        } finally {
            ldloc response
            call void 'std'::'webview_release'(native int)
            ldloc content
            call void 'std'::'webview_release'(native int)
            endfinally
        }
    IL_end:
        ret
    }

    .method private static hidebysig void 'webview_release'(native int 'object') cil managed {
        .maxstack 1
        ldarg 'object'
        brfalse IL_end
        ldarg 'object'
        call int32 [System.Runtime.InteropServices]System.Runtime.InteropServices.Marshal::Release(native int)
        pop
    IL_end:
        ret
    }

    // 以下の関数は、開始する前と、`webview_close`の後は、何もしない

    // `text`を、ページに送る
    .method public static hidebysig void 'webview_post'(object 'view', string 'text') cil managed {
        .maxstack 2
        .locals init (class 'webview.page' page)
        ldarg 'view'
        castclass 'webview'
        ldfld class 'webview.page' 'webview'::'page'
        stloc page
        ldloc page
        brfalse IL_end
        ldloc page
        ldarg 'text'
        callvirt instance void 'webview.page'::'post_string'(string)
    IL_end:
        ret
    }

    .method public static hidebysig void 'webview_reload'(object 'view') cil managed {
        .maxstack 1
        .locals init (class 'webview.page' page)
        ldarg 'view'
        castclass 'webview'
        ldfld class 'webview.page' 'webview'::'page'
        stloc page
        ldloc page
        brfalse IL_end
        ldloc page
        callvirt instance void 'webview.page'::'reload'()
    IL_end:
        ret
    }

    // ウィンドウの中の、左上から`width`と`height`の範囲に表示する
    .method public static hidebysig void 'webview_resize'(object 'view', int32 'width', int32 'height') cil managed {
        .maxstack 2
        .locals init (class 'webview.controller' controller, valuetype 'webview.rect' bounds)
        ldarg 'view'
        castclass 'webview'
        ldfld class 'webview.controller' 'webview'::'controller'
        stloc controller
        ldloc controller
        brfalse IL_end
        ldloca bounds
        ldarg 'width'
        stfld int32 'webview.rect'::'right'
        ldloca bounds
        ldarg 'height'
        stfld int32 'webview.rect'::'bottom'
        ldloc controller
        ldloc bounds
        callvirt instance void 'webview.controller'::'set_bounds'(valuetype 'webview.rect')
    IL_end:
        ret
    }

    // ウィンドウを移動した後に呼び出す。ページの中の、メニューなどの位置が変わる
    .method public static hidebysig void 'webview_moved'(object 'view') cil managed {
        .maxstack 1
        .locals init (class 'webview.controller' controller)
        ldarg 'view'
        castclass 'webview'
        ldfld class 'webview.controller' 'webview'::'controller'
        stloc controller
        ldloc controller
        brfalse IL_end
        ldloc controller
        callvirt instance void 'webview.controller'::'notify_moved'()
    IL_end:
        ret
    }

    // キーボードの入力を、ページに渡す
    .method public static hidebysig void 'webview_focus'(object 'view') cil managed {
        .maxstack 2
        .locals init (class 'webview.controller' controller)
        ldarg 'view'
        castclass 'webview'
        ldfld class 'webview.controller' 'webview'::'controller'
        stloc controller
        ldloc controller
        brfalse IL_end
        ldloc controller
        ldc.i4.0
        callvirt instance void 'webview.controller'::'move_focus'(int32)
    IL_end:
        ret
    }

    .method public static hidebysig void 'webview_close'(object 'view') cil managed {
        .maxstack 2
        .locals init (class 'webview' self, class 'webview.controller' controller)
        ldarg 'view'
        castclass 'webview'
        stloc self
        ldloc self
        ldfld class 'webview.controller' 'webview'::'controller'
        stloc controller
        ldloc self
        ldnull
        stfld class 'webview.page' 'webview'::'page'
        ldloc self
        ldnull
        stfld class 'webview.controller' 'webview'::'controller'
        ldloc controller
        brfalse IL_end
        ldloc controller
        callvirt instance void 'webview.controller'::'close'()
    IL_end:
        ret
    }
}
