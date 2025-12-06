use crate::{
    luz::obj::{LuzObj, Numeral, TableRef},
    luz_fn, luz_table,
    runner::err::LuzRuntimeError,
};

pub fn luz_test_lib(_registry: TableRef) -> LuzObj {
    let table = luz_table! {
        assert: luz_table! {
            eq: luz_fn!([0](actual, expected, message) {
                let test = actual == expected;
                if test {
                    Ok(vec![test.into(), message])
                } else {
                    if message.is_nil() {
                        Err(LuzRuntimeError::message(
                            format!("Assertion failed.\n\tExpected: {}\n\tGot:      {}", expected, actual)
                        ))
                    } else {
                        Err(LuzRuntimeError::ErrorObj(message))
                    }
                }
            }),
            neq: luz_fn!([2](actual, expected, message) {
                let test = actual != expected;
                if test {
                    Ok(vec![test.into(), message])
                } else {
                    if message.is_nil() {
                        Err(LuzRuntimeError::message(
                            format!("Assertion failed.\n\tExpected not: {}\n\tGot:          {}", expected, actual)
                        ))
                    } else {
                        Err(LuzRuntimeError::ErrorObj(message))
                    }
                }
            })
        },
    };

    table
}

pub fn luz_debug_lib(_registry: TableRef) -> LuzObj {
    let table = luz_table! {
        scope: luz_table! {
            upvalues: luz_fn!([0, runner]() {
                dbg!(runner.scope().upvalues());

                Ok(vec![])
            }),

            tostring: luz_fn!([0, runner]() {
                println!("{}", runner.scope().instructions_to_string());

                Ok(vec![])
            }),

            instructions: luz_fn!([0, runner](
                nb_before_pc @ (LuzObj::Numeral(Numeral::Int(..)) | LuzObj::Nil),
                nb_after_pc @ (LuzObj::Numeral(Numeral::Int(..)) | LuzObj::Nil),
            ) {
                let LuzObj::Numeral(Numeral::Int(nb_before_pc)) = nb_before_pc.or(LuzObj::int(10)) else {
                    unreachable!()
                };
                let LuzObj::Numeral(Numeral::Int(nb_after_pc)) = nb_after_pc.or(LuzObj::int(10)) else {
                    unreachable!()
                };

                let pc = runner.pc() as i64;
                let nb_before = (pc - nb_before_pc).max(0) as usize;
                let nb_after = (pc + nb_after_pc).max(pc) as usize + 1;
                let scope = runner.scope();
                let insts = &scope.instructions()[nb_before..nb_after.min(scope.instructions().len())];

                let insts_width = (pc + nb_after_pc + 1).to_string().len() + 4;

                let mut result = String::new();
                for (i, inst) in insts.iter().enumerate() {
                    result += &format!(
                        "{:<insts_width$} {}\n",
                        format!("[{}]", nb_before + i + 1),
                        inst.debug(&runner.scope(), nb_before + i + 1)
                    );
                }

                eprintln!("Instructions {}-{} (pc={}):\n{}", nb_before, nb_after, pc, result);

                Ok(vec![])
            }),
        },
    };

    table
}
