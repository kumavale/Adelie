//! 関数の実行に必要な、スタックの深さ

use crate::codegen::inst::Inst;
use std::collections::HashMap;

/// `.maxstack`に指定できる、一番大きな値
pub const MAX_STACK: usize = u16::MAX as usize;

/// `insts`を実行する時に、スタックに同時に積まれる値の数の最大値。実行されない命令は数えない
pub fn max_stack(insts: &[Inst]) -> usize {
    let labels = insts
        .iter()
        .enumerate()
        .filter_map(|(i, inst)| match inst {
            Inst::Label(label) => Some((label.as_str(), i)),
            _ => None,
        })
        .collect::<HashMap<_, _>>();
    // それぞれの命令を実行する前の深さ。まだ調べていない命令は`None`
    let mut depths = vec![None; insts.len()];
    let mut nexts = vec![(0, 0)];
    // 例外が発生した場合の処理には、前の命令からは進まない
    nexts.extend(insts.iter().enumerate().filter_map(|(i, inst)| match inst {
        Inst::Fault | Inst::Catch(_) => Some((i, 0)),
        _ => None,
    }));
    let mut max = 0;
    while let Some((mut i, mut depth)) = nexts.pop() {
        while let Some(inst) = insts.get(i) {
            if let Some(known) = depths[i] {
                debug_assert_eq!(known, depth, "`{inst}`に進む時の、スタックの深さが違う");
                break;
            }
            depths[i] = Some(depth);
            i += 1;
            let (pops, pushes) = stack_effect(inst);
            debug_assert!(depth >= pops, "スタックの値が足りない: `{inst}`");
            depth = depth.saturating_sub(pops) + pushes;
            max = max.max(depth);
            if matches!(inst, Inst::Leave(_)) {
                // 残っている値は捨てる
                depth = 0;
            }
            if let Some(target) = inst.target() {
                debug_assert!(labels.contains_key(target), "ラベルがない: `{inst}`");
                nexts.extend(labels.get(target).map(|label| (*label, depth)));
            }
            if inst.is_end() {
                break;
            }
        }
    }
    max
}

/// 命令が、スタックから取り出す値の数と、積む値の数
fn stack_effect(inst: &Inst) -> (usize, usize) {
    match inst {
        // `ret`で残っている値は、呼び出し元には渡らない
        Inst::Label(_)
        | Inst::Mark(_)
        | Inst::Br(_)
        | Inst::Constrained(_)
        | Inst::Nop
        | Inst::Ret
        | Inst::Try
        | Inst::Fault
        | Inst::EndTry
        | Inst::Endfault
        | Inst::Leave(_)
        | Inst::Own(_)
        | Inst::Disown(_)
        | Inst::Drop(_) => (0, 0),
        Inst::Guard(_) => (1, 1),
        Inst::Either(either) => stack_effect(&either.plain),
        Inst::Catch(_)
        | Inst::Ldarg(_)
        | Inst::Ldarga(_)
        | Inst::LdcI4(_)
        | Inst::LdcI8(_)
        | Inst::LdcR4(_)
        | Inst::LdcR8(_)
        | Inst::Ldftn(_)
        | Inst::Ldloc(_)
        | Inst::Ldloca(_)
        | Inst::Ldnull
        | Inst::Ldsfld(_)
        | Inst::Ldsflda(_)
        | Inst::Ldstr(_) => (0, 1),
        Inst::Brfalse(_)
        | Inst::Brtrue(_)
        | Inst::Initobj(_)
        | Inst::Pop
        | Inst::Starg(_)
        | Inst::Stloc(_)
        | Inst::Stsfld(_)
        | Inst::Throw => (1, 0),
        Inst::Box(_)
        | Inst::ConvI
        | Inst::ConvI1
        | Inst::ConvI2
        | Inst::ConvI4
        | Inst::ConvI8
        | Inst::ConvR4
        | Inst::ConvR8
        | Inst::ConvRUn
        | Inst::ConvU
        | Inst::ConvU1
        | Inst::ConvU2
        | Inst::ConvU4
        | Inst::ConvU8
        | Inst::Ldfld(_)
        | Inst::Ldflda(_)
        | Inst::LdindI
        | Inst::Ldlen
        | Inst::Ldobj(_)
        | Inst::Neg
        | Inst::Newarr(_)
        | Inst::Not
        | Inst::UnboxAny(_)
        | Inst::Isinst(_) => (1, 1),
        Inst::Dup => (1, 2),
        Inst::Beq(_)
        | Inst::Bge(_)
        | Inst::BgeUn(_)
        | Inst::Bgt(_)
        | Inst::BgtUn(_)
        | Inst::Blt(_)
        | Inst::BltUn(_)
        | Inst::BneUn(_)
        | Inst::Stfld(_)
        | Inst::StindI
        | Inst::Stobj(_) => (2, 0),
        Inst::Add
        | Inst::And
        | Inst::Ceq
        | Inst::Cgt
        | Inst::CgtUn
        | Inst::Clt
        | Inst::CltUn
        | Inst::Div
        | Inst::DivUn
        | Inst::Ldelem(_)
        | Inst::Ldelema(_)
        | Inst::Mul
        | Inst::Or
        | Inst::Rem
        | Inst::RemUn
        | Inst::Shl
        | Inst::Shr
        | Inst::ShrUn
        | Inst::Sub
        | Inst::Xor => (2, 1),
        Inst::Stelem(_) | Inst::StelemRef => (3, 0),
        Inst::Call(method) | Inst::Callvirt(method) => (
            method.params.len() + usize::from(method.is_instance),
            usize::from(method.rettype != "void"),
        ),
        Inst::Newobj(method) => (method.params.len(), 1),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::codegen::inst::IlMethod;

    #[test]
    fn counts_the_values_of_calls() {
        let params = ["class [A]'F`2'<int32, string>", "int32[,]"];
        for (inst, effect) in [
            (Inst::Call(IlMethod::new("void", "'C'", "f", &[])), (0, 0)),
            (
                Inst::Call(IlMethod::new("int32", "'C'", "f", &params)),
                (2, 1),
            ),
            (
                Inst::Callvirt(IlMethod::instance("void", "'C'", "f", &params)),
                (3, 0),
            ),
            (Inst::Newobj(IlMethod::constructor("'C'", &params)), (2, 1)),
            (
                Inst::Ldftn(IlMethod::new("void", "'C'", "f", &params)),
                (0, 1),
            ),
        ] {
            assert_eq!(effect, stack_effect(&inst), "{inst}");
        }
    }

    #[test]
    fn finds_the_deepest_point() {
        let (push, add, pop) = (Inst::LdcI4(1), Inst::Add, Inst::Pop);
        let label = |name: &str| Inst::Label(name.to_string());
        assert_eq!(0, max_stack(&[]));
        assert_eq!(
            3,
            max_stack(&[
                push.clone(),
                push.clone(),
                push.clone(),
                add.clone(),
                add.clone(),
                pop.clone(),
            ])
        );
        // どちらの分岐でも、値を1つ積む
        assert_eq!(
            2,
            max_stack(&[
                push.clone(),
                push.clone(),
                Inst::Brfalse("else".to_string()),
                push.clone(),
                Inst::Br("end".to_string()),
                label("else"),
                push.clone(),
                label("end"),
                add,
                pop.clone(),
            ])
        );
        // ループの先頭には、後ろからだけ進む
        assert_eq!(
            1,
            max_stack(&[
                Inst::Br("next".to_string()),
                label("body"),
                push.clone(),
                pop,
                label("next"),
                push,
                Inst::Brtrue("body".to_string()),
            ])
        );
    }
}
