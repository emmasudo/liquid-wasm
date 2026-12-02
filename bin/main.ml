open Liquid_wasm
open Types

(*udiv example
  (func $main
    i32.const 2
    i32.const 1
    call $udiv
    drop
  )
  (func $udiv (param i32) (param {v:i32 | v <> 0}) (result i32)
    local.get 0
    local.get 1
    i32.div_u
  )
*)

let safe_div_type = { params = [ i32; i32 ]; results = [ i32 ] }

let safe_div =
  {
    ftype = 0l;
    locals = [];
    body =
      [
        LocalGet 1l;
        If
          ( BlockTypeVal (Some i32),
            [ LocalGet 0l; LocalGet 1l; I32DivU ],
            [ I32Const 0l ] );
      ];
  }

let example = { types = [ safe_div_type ]; funcs = [ safe_div ] }

let () =
  Typing.check_module example;
  print_endline "module is well-typed"
