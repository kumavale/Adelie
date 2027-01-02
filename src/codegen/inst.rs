//! ILの命令

use crate::codegen::debug::Mark;
use std::fmt;

/// `call`などで使う関数
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IlMethod {
    pub is_instance: bool,
    pub rettype: String,
    pub owner: String,
    /// `'`で囲む前の名前
    pub name: String,
    /// `<int32>`のような、名前の後ろに書く型引数。ない場合は空になる
    pub type_args: String,
    pub params: Vec<String>,
}

impl IlMethod {
    /// 型引数のない、静的な関数
    pub fn new(rettype: &str, owner: &str, name: &str, params: &[&str]) -> Self {
        IlMethod {
            is_instance: false,
            rettype: rettype.to_string(),
            owner: owner.to_string(),
            name: name.to_string(),
            type_args: String::new(),
            params: params.iter().map(|ty| ty.to_string()).collect(),
        }
    }

    /// インスタンスの関数
    pub fn instance(rettype: &str, owner: &str, name: &str, params: &[&str]) -> Self {
        IlMethod {
            is_instance: true,
            ..Self::new(rettype, owner, name, params)
        }
    }

    pub fn constructor(owner: &str, params: &[&str]) -> Self {
        Self::instance("void", owner, ".ctor", params)
    }
}

impl fmt::Display for IlMethod {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.is_instance {
            write!(f, "instance ")?;
        }
        write!(
            f,
            "{} {}::'{}'{}({})",
            self.rettype,
            self.owner,
            self.name,
            self.type_args,
            self.params.join(", ")
        )
    }
}

/// `ldfld`などで使うフィールド
#[derive(Clone, Debug)]
pub struct IlField {
    pub ty: String,
    pub owner: String,
    /// `'`で囲む前の名前
    pub name: String,
}

impl fmt::Display for IlField {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{} {}::'{}'", self.ty, self.owner, self.name)
    }
}

/// 1つの命令。型の名前は、ILでの書き方のまま入れる
#[derive(Clone, Debug)]
pub enum Inst {
    /// 命令ではなく、`br`などで移動する場所
    Label(String),

    // 計算
    Add,
    And,
    Div,
    DivUn,
    Mul,
    Neg,
    Not,
    Or,
    Rem,
    RemUn,
    Shl,
    Shr,
    ShrUn,
    Sub,
    Xor,

    // 比較
    Ceq,
    Cgt,
    CgtUn,
    Clt,
    CltUn,

    // 数値の変換
    ConvI,
    ConvI1,
    ConvI2,
    ConvI4,
    ConvI8,
    ConvR4,
    ConvR8,
    ConvRUn,
    ConvU,
    ConvU1,
    ConvU2,
    ConvU4,
    ConvU8,

    // スタック
    Dup,
    Nop,
    Pop,

    // 定数
    LdcI4(i32),
    LdcI8(i64),
    LdcR4(f32),
    LdcR8(f64),
    Ldnull,
    /// エスケープする前の文字列
    Ldstr(String),

    // 変数と仮引数。変数は、番号か名前で指定する
    Ldarg(usize),
    Ldarga(usize),
    Ldloc(String),
    Ldloca(String),
    Starg(usize),
    Stloc(String),

    // アドレスの先の値
    LdindI,
    Initobj(String),
    Ldobj(String),
    StindI,
    Stobj(String),

    // `System.Object`への変換
    Box(String),
    UnboxAny(String),
    /// 型が違う場合は`null`になる
    Isinst(String),

    // 配列
    Ldelem(String),
    Ldelema(String),
    Ldlen,
    Newarr(String),
    Stelem(String),
    StelemRef,

    // フィールド
    Ldfld(IlField),
    Ldflda(IlField),
    Ldsfld(IlField),
    Ldsflda(IlField),
    Stsfld(IlField),
    Stfld(IlField),

    // 関数
    Call(IlMethod),
    Callvirt(IlMethod),
    /// 次の`call`か`callvirt`で、`self`のアドレスが指す値の型
    Constrained(String),
    Ldftn(IlMethod),
    Newobj(IlMethod),

    // 他の場所への移動
    Beq(String),
    Bge(String),
    BgeUn(String),
    Bgt(String),
    BgtUn(String),
    Blt(String),
    BltUn(String),
    BneUn(String),
    Br(String),
    Brfalse(String),
    Brtrue(String),
    Ret,
    Throw,

    // 例外が発生した場合の処理。`.try { .. } fault { .. }`のように囲む
    Try,
    Fault,
    /// 指定した型の例外を、スタックに積む
    Catch(String),
    EndTry,
    Endfault,
    /// 囲んだ範囲から外に移動する
    Leave(String),

    // 値の後始末。`codegen/drops.rs`で、他の命令に置き換える。番号は、値を入れた場所を表す
    /// 値が入った
    Own(usize),
    /// 値を他の場所に移動した
    Disown(usize),
    /// 値が残っている場合は、後始末をする
    Drop(usize),
    /// スタックにある値を残したまま、別の場所にも入れる
    Guard(usize),
    Either(Box<Either>),

    /// 命令ではなく、デバッグ情報のための印。ILには書かない
    Mark(Box<Mark>),
}

/// 後始末が必要かどうかによって変わる命令。スタックへの影響は同じ
#[derive(Clone, Debug)]
pub struct Either {
    pub plain: Inst,
    pub dropping: Inst,
    /// 後始末が必要な場合がある、型引数のILでの型。必ず必要な場合は空になる
    pub params: Vec<String>,
}

impl Inst {
    /// 移動することがある場所
    pub fn target(&self) -> Option<&str> {
        match self {
            Inst::Beq(label)
            | Inst::Bge(label)
            | Inst::BgeUn(label)
            | Inst::Bgt(label)
            | Inst::BgtUn(label)
            | Inst::Blt(label)
            | Inst::BltUn(label)
            | Inst::BneUn(label)
            | Inst::Br(label)
            | Inst::Brfalse(label)
            | Inst::Brtrue(label)
            | Inst::Leave(label) => Some(label),
            _ => None,
        }
    }

    /// 後ろの命令には進まないか
    pub fn is_end(&self) -> bool {
        matches!(
            self,
            Inst::Br(_) | Inst::Ret | Inst::Throw | Inst::Leave(_) | Inst::Endfault
        )
    }

    /// 型の名前を、`convert`で置き換える
    pub fn convert_types(&mut self, convert: impl Fn(&mut String)) {
        match self {
            Inst::Initobj(ty)
            | Inst::Ldobj(ty)
            | Inst::Stobj(ty)
            | Inst::Box(ty)
            | Inst::UnboxAny(ty)
            | Inst::Isinst(ty)
            | Inst::Ldelem(ty)
            | Inst::Ldelema(ty)
            | Inst::Newarr(ty)
            | Inst::Stelem(ty)
            | Inst::Constrained(ty) => convert(ty),
            Inst::Ldfld(field)
            | Inst::Ldflda(field)
            | Inst::Ldsfld(field)
            | Inst::Ldsflda(field)
            | Inst::Stfld(field)
            | Inst::Stsfld(field) => {
                convert(&mut field.ty);
                convert(&mut field.owner);
            }
            Inst::Call(method)
            | Inst::Callvirt(method)
            | Inst::Ldftn(method)
            | Inst::Newobj(method) => {
                convert(&mut method.rettype);
                convert(&mut method.owner);
                convert(&mut method.type_args);
                method.params.iter_mut().for_each(convert);
            }
            _ => (),
        }
    }
}

impl fmt::Display for Inst {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Inst::Label(label) => write!(f, "{label}:"),
            Inst::Add => write!(f, "add"),
            Inst::And => write!(f, "and"),
            Inst::Div => write!(f, "div"),
            Inst::DivUn => write!(f, "div.un"),
            Inst::Mul => write!(f, "mul"),
            Inst::Neg => write!(f, "neg"),
            Inst::Not => write!(f, "not"),
            Inst::Or => write!(f, "or"),
            Inst::Rem => write!(f, "rem"),
            Inst::RemUn => write!(f, "rem.un"),
            Inst::Shl => write!(f, "shl"),
            Inst::Shr => write!(f, "shr"),
            Inst::ShrUn => write!(f, "shr.un"),
            Inst::Sub => write!(f, "sub"),
            Inst::Xor => write!(f, "xor"),
            Inst::Ceq => write!(f, "ceq"),
            Inst::Cgt => write!(f, "cgt"),
            Inst::CgtUn => write!(f, "cgt.un"),
            Inst::Clt => write!(f, "clt"),
            Inst::CltUn => write!(f, "clt.un"),
            Inst::ConvI => write!(f, "conv.i"),
            Inst::ConvI1 => write!(f, "conv.i1"),
            Inst::ConvI2 => write!(f, "conv.i2"),
            Inst::ConvI4 => write!(f, "conv.i4"),
            Inst::ConvI8 => write!(f, "conv.i8"),
            Inst::ConvR4 => write!(f, "conv.r4"),
            Inst::ConvR8 => write!(f, "conv.r8"),
            Inst::ConvRUn => write!(f, "conv.r.un"),
            Inst::ConvU => write!(f, "conv.u"),
            Inst::ConvU1 => write!(f, "conv.u1"),
            Inst::ConvU2 => write!(f, "conv.u2"),
            Inst::ConvU4 => write!(f, "conv.u4"),
            Inst::ConvU8 => write!(f, "conv.u8"),
            Inst::Dup => write!(f, "dup"),
            Inst::Nop => write!(f, "nop"),
            Inst::Pop => write!(f, "pop"),
            // 小さな値は、オペランドのない短い命令になる
            Inst::LdcI4(value @ 0..=8) => write!(f, "ldc.i4.{value}"),
            Inst::LdcI4(value) => write!(f, "ldc.i4 {value}"),
            Inst::LdcI8(value) => write!(f, "ldc.i8 {value}"),
            Inst::LdcR4(value) if is_simple((*value).into()) => write!(f, "ldc.r4 {value}"),
            Inst::LdcR4(value) => write!(f, "ldc.r4 float32(0x{:08X})", value.to_bits()),
            Inst::LdcR8(value) if is_simple(*value) => write!(f, "ldc.r8 {value}"),
            Inst::LdcR8(value) => write!(f, "ldc.r8 float64(0x{:016X})", value.to_bits()),
            Inst::Ldnull => write!(f, "ldnull"),
            Inst::Ldstr(value) => write!(f, "ldstr {}", string_literal(value)),
            Inst::Ldarg(index) => write!(f, "ldarg {index}"),
            Inst::Ldarga(index) => write!(f, "ldarga {index}"),
            Inst::Ldloc(variable) => write!(f, "ldloc {variable}"),
            Inst::Ldloca(variable) => write!(f, "ldloca {variable}"),
            Inst::Starg(index) => write!(f, "starg {index}"),
            Inst::Stloc(variable) => write!(f, "stloc {variable}"),
            Inst::LdindI => write!(f, "ldind.i"),
            Inst::Initobj(ty) => write!(f, "initobj {ty}"),
            Inst::Ldobj(ty) => write!(f, "ldobj {ty}"),
            Inst::StindI => write!(f, "stind.i"),
            Inst::Stobj(ty) => write!(f, "stobj {ty}"),
            Inst::Box(ty) => write!(f, "box {ty}"),
            Inst::UnboxAny(ty) => write!(f, "unbox.any {ty}"),
            Inst::Isinst(ty) => write!(f, "isinst {ty}"),
            Inst::Ldelem(ty) => write!(f, "ldelem {ty}"),
            Inst::Ldelema(ty) => write!(f, "ldelema {ty}"),
            Inst::Ldlen => write!(f, "ldlen"),
            Inst::Newarr(ty) => write!(f, "newarr {ty}"),
            Inst::Stelem(ty) => write!(f, "stelem {ty}"),
            Inst::StelemRef => write!(f, "stelem.ref"),
            Inst::Ldfld(field) => write!(f, "ldfld {field}"),
            Inst::Ldflda(field) => write!(f, "ldflda {field}"),
            Inst::Ldsfld(field) => write!(f, "ldsfld {field}"),
            Inst::Ldsflda(field) => write!(f, "ldsflda {field}"),
            Inst::Stsfld(field) => write!(f, "stsfld {field}"),
            Inst::Stfld(field) => write!(f, "stfld {field}"),
            Inst::Call(method) => write!(f, "call {method}"),
            Inst::Callvirt(method) => write!(f, "callvirt {method}"),
            Inst::Constrained(ty) => write!(f, "constrained. {ty}"),
            Inst::Ldftn(method) => write!(f, "ldftn {method}"),
            Inst::Newobj(method) => write!(f, "newobj {method}"),
            Inst::Beq(label) => write!(f, "beq {label}"),
            Inst::Bge(label) => write!(f, "bge {label}"),
            Inst::BgeUn(label) => write!(f, "bge.un {label}"),
            Inst::Bgt(label) => write!(f, "bgt {label}"),
            Inst::BgtUn(label) => write!(f, "bgt.un {label}"),
            Inst::Blt(label) => write!(f, "blt {label}"),
            Inst::BltUn(label) => write!(f, "blt.un {label}"),
            Inst::BneUn(label) => write!(f, "bne.un {label}"),
            Inst::Br(label) => write!(f, "br {label}"),
            Inst::Brfalse(label) => write!(f, "brfalse {label}"),
            Inst::Brtrue(label) => write!(f, "brtrue {label}"),
            Inst::Ret => write!(f, "ret"),
            Inst::Throw => write!(f, "throw"),
            Inst::Try => write!(f, ".try {{"),
            Inst::Fault => write!(f, "}} fault {{"),
            Inst::Catch(ty) => write!(f, "}} catch {ty} {{"),
            Inst::EndTry => write!(f, "}}"),
            Inst::Endfault => write!(f, "endfault"),
            Inst::Leave(label) => write!(f, "leave {label}"),
            Inst::Mark(_) => Ok(()),
            Inst::Own(_) | Inst::Disown(_) | Inst::Drop(_) | Inst::Guard(_) | Inst::Either(_) => {
                unreachable!("replaced by `codegen/drops.rs`")
            }
        }
    }
}

/// 10進数で書いてもよい値か。
/// ilasmは、大きな値を64ビットの整数として読み、桁の多い値を読めないので、ビット列で書く。`-0.0`と`NaN`も同じ
fn is_simple(value: f64) -> bool {
    value.is_sign_positive() && value == 0.0 || (1e-5..1e15).contains(&value.abs())
}

/// `value`を表す、`ldstr`のオペランド
fn string_literal(value: &str) -> String {
    if value
        .chars()
        .any(|c| c.is_control() && !matches!(c, '\n' | '\r' | '\t'))
    {
        // ilasmの文字列リテラルでは表せないので、UTF-16のバイト列で書く
        let bytes = value
            .encode_utf16()
            .flat_map(u16::to_le_bytes)
            .map(|byte| format!("{byte:02X}"))
            .collect::<Vec<_>>()
            .join(" ");
        return format!("bytearray({bytes})");
    }
    let mut escaped = String::new();
    for c in value.chars() {
        match c {
            '\n' => escaped.push_str("\\n"),
            '\r' => escaped.push_str("\\r"),
            '\t' => escaped.push_str("\\t"),
            '"' | '\\' => escaped.extend(['\\', c]),
            _ => escaped.push(c),
        }
    }
    format!("\"{escaped}\"")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn writes_instructions() {
        let field = IlField {
            ty: "!0".to_string(),
            owner: "class 'C`1'<int32>".to_string(),
            name: "x".to_string(),
        };
        let method = IlMethod {
            type_args: "<string>".to_string(),
            ..IlMethod::instance("void", "'C'", "f", &["int32", "!!0"])
        };
        for (inst, expect) in [
            (Inst::Label("IL_end".to_string()), "IL_end:"),
            (Inst::LdcI4(0), "ldc.i4.0"),
            (Inst::LdcI4(8), "ldc.i4.8"),
            (Inst::LdcI4(9), "ldc.i4 9"),
            (Inst::LdcI4(-1), "ldc.i4 -1"),
            (Inst::LdcI8(0), "ldc.i8 0"),
            (Inst::Ldfld(field), "ldfld !0 class 'C`1'<int32>::'x'"),
            (
                Inst::Call(method),
                "call instance void 'C'::'f'<string>(int32, !!0)",
            ),
            (
                Inst::Newobj(IlMethod::constructor("'C'", &[])),
                "newobj instance void 'C'::'.ctor'()",
            ),
        ] {
            assert_eq!(expect, inst.to_string());
        }
    }

    #[test]
    fn writes_floats() {
        for (value, expect) in [
            (0.0, "0"),
            (1.5, "1.5"),
            (-0.00001, "-0.00001"),
            (-0.0, "float64(0x8000000000000000)"),
            (1e15, "float64(0x430C6BF526340000)"),
            (0.000001, "float64(0x3EB0C6F7A0B5ED8D)"),
            (f64::INFINITY, "float64(0x7FF0000000000000)"),
        ] {
            assert_eq!(format!("ldc.r8 {expect}"), Inst::LdcR8(value).to_string());
        }
        assert_eq!("ldc.r4 0.1", Inst::LdcR4(0.1).to_string());
        assert_eq!(
            "ldc.r4 float32(0x7F800000)",
            Inst::LdcR4(f32::INFINITY).to_string()
        );
    }

    #[test]
    fn escapes_strings() {
        for (value, expect) in [
            ("", r#""""#),
            ("a\"b\\c", r#""a\"b\\c""#),
            ("1\n2\r3\t", r#""1\n2\r3\t""#),
            ("a\0", "bytearray(61 00 00 00)"),
        ] {
            assert_eq!(
                format!("ldstr {expect}"),
                Inst::Ldstr(value.to_string()).to_string()
            );
        }
    }

    #[test]
    fn converts_only_types() {
        let convert = |mut inst: Inst| {
            inst.convert_types(|ty| *ty = ty.replace("!!'", "!'"));
            inst.to_string()
        };
        assert_eq!("box !'T'", convert(Inst::Box("!!'T'".to_string())),);
        assert_eq!(
            "call !'T' 'C'::'f'(!'T')",
            convert(Inst::Call(IlMethod::new("!!'T'", "'C'", "f", &["!!'T'"])))
        );
        assert_eq!("ldstr \"!!'T'\"", convert(Inst::Ldstr("!!'T'".to_string())));
    }
}
