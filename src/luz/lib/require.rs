use std::{cell::RefCell, rc::Rc};

use crate::{
    load,
    luz::{
        lib::{
            debug::debug_lib,
            luz::{luz_debug_lib, luz_test_lib},
            LuzNativeLib,
        },
        obj::{AsUTF8Unchecked, LuzObj, LuzType, TableRef},
    },
    luz_fn, luz_let, luz_table,
    runner::err::LuzRuntimeError,
};

pub fn package_lib(registry: TableRef) -> LuzNativeLib {
    let preload = luz_table! {
        debug: luz_fn!([0, runner]() {
            Ok(vec![debug_lib(runner.registry())])
        }),
        "luz:test": luz_fn!([0, runner]() {
            Ok(vec![luz_test_lib(runner.registry())])
        }),
        "luz:debug": luz_fn!([0, runner]() {
            Ok(vec![luz_debug_lib(runner.registry())])
        }),
    };

    let require_fn = luz_fn!([1, runner](*args) {
        let loaded = runner.registry().borrow().rawget(&LuzObj::str("package.loaded")).as_table_or_err()?;

        luz_let!(modname =? args.get(0); else "bad argument #1 to 'require' (expected string)");

        {
            let loaded = loaded.borrow();
            let module = loaded.rawget(modname);
            if !module.is_nil() {
                return Ok(vec![module.clone()]);
            }
        }

        let package = runner.get_val("package").ok_or(LuzRuntimeError::message(
            "Variable named 'package' not found",
        ))?.as_table_or_err()?;

        let searchers = package.borrow().rawget(&LuzObj::str("searchers")).as_table_or_err()?;

        let len = searchers.borrow().len();
        // Iterate over searchers
        // If one returns a function, call it to load the module
        for searcher_idx in 1..=len {
            let searchers = searchers.borrow();
            let searcher = searchers.rawget(&LuzObj::int(searcher_idx as i64));
            // Expecting a function
            luz_let!(LuzObj::Function(f) = searcher);
            // Call the searcher
            let result = f.borrow().call(runner, vec![modname.clone()], vec![])?;

            // If it returns a function, call it to load the module
            if !result.is_empty() && result[0].type_is(LuzType::Function) {
                luz_let!(LuzObj::Function(ref loader) = result[0]);

                let loader_data = result.get(1).unwrap_or(&LuzObj::Nil);

                // Call the loader
                let module = loader.borrow().call(runner, vec![modname.clone(), loader_data.clone()], vec![])?;

                if module.is_empty() || module[0].is_nil() {
                    let mut loaded = loaded.borrow_mut();
                    let module_val = loaded.get_or_insert(modname, true.into());
                    return Ok(vec![module_val, loader_data.clone()]);
                } else {
                    let mut loaded = loaded.borrow_mut();
                    let module_val = loaded.get_or_insert(modname, module[0].clone());
                    return Ok(vec![module_val, loader_data.clone()]);
                }
            }
        }


        Err(LuzRuntimeError::message(format!("module '{}' not found", modname)))
    });

    let loaded = luz_table! {};

    registry
        .borrow_mut()
        .rawset(LuzObj::str("package.loaded"), loaded);

    registry
        .borrow_mut()
        .rawset(LuzObj::str("package.preload"), preload);

    let search_path = luz_fn!([4](LuzObj::String(name), LuzObj::String(path), sep @ (LuzObj::String(..) | LuzObj::Nil), rep @ (LuzObj::String(..) | LuzObj::Nil)) {
        let path = path.as_utf8_string_unchecked();
        let templates = path.split(';');
        let sep = if sep.is_nil() { "." } else { &sep.to_string() };
        let rep = if rep.is_nil() { "/" } else { &rep.to_string() };

        let name = name.as_utf8_string_unchecked().replace(sep, rep);
        let mut tried = vec![];
        for template in templates {
            let path = template.replace('?', &name);
            tried.push(path.clone());
            if std::fs::exists(&path).is_ok_and(|exists| exists) {
                return Ok(vec![LuzObj::String(path.into_bytes())])
            }
        }

        Ok(vec![LuzObj::Nil, LuzObj::str(&tried.join(";"))])
    });

    let searchers = luz_table![
        luz_fn!([1, runner](modname) {
            let preload = runner.registry().borrow().rawget(&LuzObj::str("package.preload")).as_table_or_err()?;
            let result = preload.borrow().rawget(&modname).clone();

            Ok(vec![result, LuzObj::str(":preload:")])
        }),
        luz_fn!([1, runner](modname) {
            let package = runner.get_val("package").ok_or(LuzRuntimeError::message(
                "Variable named 'package' not found",
            ))?.as_table_or_err()?;

            let env = runner.registry().borrow().rawget(&LuzObj::str("_G")).clone();

            let package = package.borrow();

            let path = package.rawget(&LuzObj::str("path"));

            let search_path = package.rawget(&LuzObj::str("searchpath"));
            luz_let!(LuzObj::Function(f) = search_path);

            let result = f.borrow().call(runner, vec![modname.clone(), path.clone()], vec![])?;

            if !result.is_empty() && result[0] != LuzObj::Nil {
                // Load the file as a module
                luz_let!(LuzObj::String(ref fs_path) = result[0]);

                let input = std::fs::read_to_string(fs_path.as_utf8_string_unchecked()).unwrap();

                let r = load(
                    Some(fs_path.as_utf8_string_unchecked()),
                    input.clone(),
                    input.clone(),
                    env,
                ).map_err(|e| LuzRuntimeError::message(e.to_string()))?;

                Ok(vec![LuzObj::Function(Rc::new(RefCell::new(r))), LuzObj::String(fs_path.to_vec())])
            } else {
                Ok(result)
            }
        }),
    ];

    let path = std::env::var("LUA_PATH_5_4")
        .or_else(|_| std::env::var("LUA_PATH"))
        .unwrap_or(String::from("./src/?.lua"));

    let reg = registry.borrow();
    let package = luz_table! {
        loaded: reg.rawget(&LuzObj::str("package.loaded")).clone(),
        preload: reg.rawget(&LuzObj::str("package.preload")).clone(),
        searchers: searchers,
        searchpath: search_path,
        path: LuzObj::str(path),
    };

    LuzNativeLib {
        exports: vec![
            (String::from("package"), package),
            (String::from("require"), require_fn),
        ],
    }
}
