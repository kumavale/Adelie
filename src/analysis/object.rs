//! .NETのオブジェクトを作る式を、コンストラクタと、プロパティなどの呼び出しに置き換える
//!
//! 型検査から後の処理では、`Size(300, 180)`は`Size::.ctor(300, 180)`、`Button { Text: "OK" }`は
//! `{ let x = Button::.ctor(); x.set_Text("OK"); x }`と同じになる。
//! .NETの型かどうかは、全ての型を登録するまで分からないので、構文解析の時ではなく、関数を処理する前に置き換える

use crate::error::{Code, Result, report_error};
use crate::program::Program;
use crate::program::function::Function;
use crate::program::object::{OBJECT_PREFIX, Object, ObjectKind};
use crate::program::resolve::NameKind;
use crate::program::types::{RRType, Type};
use crate::syntax::ast::{FieldName, Node, NodeKind, Path};
use crate::syntax::builder::{
    new_assign_node, new_block_node, new_empty_node, new_field_node, new_function_call_node,
    new_let_node, new_method_call_node, new_semi_node, new_variable_node,
};
use crate::syntax::token::Token;
use crate::utils::similar;
use std::cell::RefCell;
use std::collections::HashSet;
use std::rc::Rc;

/// 書き込めないコレクションのプロパティに、要素を加えるメソッド
const ADD_METHOD: &str = "Add";

/// `func`と、その中のクロージャの本体を置き換える。誤りがある場合は、エラーを報告する
pub fn expand_objects(p: &Program, func: &Function) {
    let closures = func.closures.iter().map(|closure| &closure.func);
    for func in [func].into_iter().chain(closures) {
        expand(p, &mut func.statements.borrow_mut());
    }
}

fn expand(p: &Program, node: &mut Node) {
    node.children_mut()
        .into_iter()
        .for_each(|child| expand(p, child));
    match &mut node.kind {
        NodeKind::Call { path, .. }
        | NodeKind::Path { path, .. }
        | NodeKind::CallValue {
            path: Some(path), ..
        } => {
            // 同じ名前の関数がある場合は、関数を優先する
            if !p.has_name(path, NameKind::Value)
                && let Some(constructor) = p.constructor_path(path)
            {
                *path = constructor;
            }
        }
        NodeKind::Struct { .. } => {
            let token = node.token;
            let written = std::mem::replace(node, new_empty_node());
            // 誤りがある場合は、エラーを報告しているので、この関数の処理は続けない
            if let Ok(created) = expand_struct(p, written, token) {
                *node = created;
            }
        }
        _ => (),
    }
}

/// `path { names: .. }`が、.NETのオブジェクトを作る式の場合は、呼び出すコンストラクタ
pub fn created_with(p: &Program, path: &Path, ty: &Type, names: &[FieldName]) -> Option<Path> {
    // `System::ValueTuple`は、この言語のタプルになる
    if let Type::Tuple(_) = ty {
        return None;
    }
    let constructor = p.constructor_path(path)?;
    // 公開されているフィールドがある.NETの構造体は、この言語の構造体と同じように作る
    let fields = p.struct_fields(ty).filter(|_| ty.is_valuetype());
    let is_struct = fields.is_some_and(|fields| {
        let has_field = |name: &FieldName| fields.iter().any(|f| f.borrow().name == name.name);
        !fields.is_empty() && names.iter().all(has_field)
    });
    (!is_struct).then_some(constructor)
}

fn expand_struct<'a>(p: &Program, node: Node<'a>, token: &'a [Token]) -> Result<Node<'a>> {
    let NodeKind::Struct {
        obj,
        path,
        args,
        names,
        values,
        base,
        constructor,
    } = node.kind
    else {
        unreachable!("呼び出す前に調べている")
    };
    let ty = obj.borrow().ty.get_type().into_shared();
    let Some(object_constructor) = created_with(p, &path, &ty, &names)
        // 引数を書いた場合は、コンストラクタを呼び出す
        .or_else(|| args.as_ref().and_then(|_| p.constructor_path(&path)))
    else {
        if args.is_some() {
            let message = "`( )` and `{ }` can be used together only to create .NET objects";
            report_error(p.at(token), Code::WrongFields, message);
            return Err(());
        }
        return Ok(Node {
            kind: NodeKind::Struct {
                obj,
                path,
                args,
                names,
                values,
                base,
                constructor,
            },
            token,
        });
    };
    if let Some(base) = base {
        let at = p.at(base.expr.token);
        report_error(
            at,
            Code::WrongFields,
            "`..` can be used only for the fields of a struct",
        );
        at.help("write the properties to set, as the others keep their default values");
        return Err(());
    }

    let scope = path.scope;
    let create = new_function_call_node(object_constructor, args.unwrap_or_default(), token);
    let name = format!("{OBJECT_PREFIX}{}", crate::seq!());
    let offset = obj.borrow().offset;
    let unknown = RRType::new(Type::Unknown);
    // 型は、コンストラクタの戻り値から決まる
    obj.replace(Object::new(name, offset, ObjectKind::Local, unknown, true));
    let mut stmts = vec![new_let_node(Rc::clone(&obj), Some(create), token)];
    let mut written = HashSet::new();
    let mut is_valid = true;
    for (name, value) in names.into_iter().zip(values) {
        if !written.insert(name.name.clone()) {
            let message = format!("`{}` is written more than once", name.name);
            report_error(p.at(name.token), Code::WrongFields, &message);
            is_valid = false;
            continue;
        }
        let member = Setting {
            p,
            ty: &ty,
            scope: &scope,
            obj: &obj,
            name: &name,
        };
        match member.expand(value) {
            Ok(settings) => stmts.extend(settings),
            Err(()) => is_valid = false,
        }
    }
    if !is_valid {
        return Err(());
    }
    stmts.push(new_variable_node(&obj, token));
    Ok(new_block_node(stmts, token))
}

/// `name: value`の`name`が指すもの
enum Member {
    /// プロパティか、イベント。値を渡すメソッドの名前
    Method(String),
    /// 書き込めないコレクションのプロパティ。プロパティを読み取るメソッドの名前
    Items(String),
    /// 書き込めないプロパティ
    ReadOnly,
    Field,
}

/// `ty`型のオブジェクトを入れた変数`obj`の、`name: value`
struct Setting<'s, 'p, 'a> {
    p: &'s Program<'p>,
    ty: &'s Type,
    scope: &'s [String],
    obj: &'s Rc<RefCell<Object>>,
    name: &'s FieldName<'a>,
}

impl<'a> Setting<'_, '_, 'a> {
    /// `value`を設定する文
    fn expand(&self, value: Node<'a>) -> Result<Vec<Node<'a>>> {
        let FieldName { name, token } = self.name;
        let object = new_variable_node(self.obj, token);
        let call = |object: Node<'a>, method: &str, args: Vec<Node<'a>>, token: &'a [Token]| {
            new_method_call_node(
                object,
                method.to_string(),
                None,
                args.into(),
                self.scope,
                token,
            )
        };
        let member = self.find(name).ok_or_else(|| self.report_unknown())?;
        match (member, value.kind) {
            (Member::Method(method), kind) => {
                let value = Node { kind, ..value };
                let setting = call(object, &method, vec![value], token);
                Ok(vec![new_semi_node(setting, token)])
            }
            (Member::Field, kind) => {
                let field = new_field_node(object, name.clone(), token);
                let value = Node { kind, ..value };
                Ok(vec![new_semi_node(
                    new_assign_node(field, value, token),
                    token,
                )])
            }
            (Member::Items(getter), NodeKind::Array { items, .. }) => {
                let add = |item: Node<'a>| {
                    let token = item.token;
                    let items = call(object.clone(), &getter, vec![], self.name.token);
                    new_semi_node(call(items, ADD_METHOD, vec![item], token), token)
                };
                Ok(items.into_iter().map(add).collect())
            }
            (member, _) => {
                let at = self.p.at(token);
                report_error(
                    at,
                    Code::ReadOnlyMember,
                    &format!("`{name}` of `{}` is read-only", self.ty_name()),
                );
                if let Member::Items(_) = member {
                    at.help(&format!(
                        "write the items to add to it in `[ ]`: `{name}: [..]`"
                    ));
                }
                Err(())
            }
        }
    }

    fn find(&self, name: &str) -> Option<Member> {
        // 使えない理由は、呼び出すメソッドの型検査で報告する
        let has_method = |method: &String| {
            (self.p)
                .find_methods(&RRType::new(self.ty.clone()), method, self.scope)
                .map_or(true, |methods| !methods.is_empty())
        };
        let setters = ["set", "add"].map(|prefix| format!("{prefix}_{name}"));
        if let Some(method) = setters.into_iter().find(has_method) {
            return Some(Member::Method(method));
        }
        if self.p.find_field(self.ty, name).is_some() {
            return Some(Member::Field);
        }
        let getter = format!("get_{name}");
        let methods = (self.p).find_methods(&RRType::new(self.ty.clone()), &getter, self.scope);
        let property = methods
            .ok()?
            .into_iter()
            .find(|func| func.params.is_empty())?;
        let items = RRType::new(property.result_type().get_type().into_shared());
        let is_collection = (self.p)
            .find_methods(&items, ADD_METHOD, self.scope)
            .is_ok_and(|methods| !methods.is_empty());
        Some(if is_collection {
            Member::Items(getter)
        } else {
            Member::ReadOnly
        })
    }

    fn report_unknown(&self) {
        let (p, name) = (self.p, &self.name.name);
        let at = p.at(self.name.token);
        if let Some(failure) = p.explain_field(self.ty, name) {
            return failure.report(at);
        }
        let ty = self.ty_name();
        report_error(
            at,
            Code::MemberNotFound,
            &format!("no property, event or field named `{name}` found for type `{ty}`"),
        );
        let Ok(library) = p.library() else {
            return;
        };
        let names = library.member_names(self.ty);
        let is_available = |name: &&String| {
            self.find(name)
                .is_some_and(|member| !matches!(member, Member::ReadOnly))
        };
        if let Some(other) = similar(name, &names).into_iter().find(is_available) {
            at.help(&format!("there is a similar name: `{other}`"));
        }
    }

    fn ty_name(&self) -> String {
        self.ty.clone().into_owned().to_string()
    }
}
