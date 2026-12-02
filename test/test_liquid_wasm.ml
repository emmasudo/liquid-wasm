open Liquid_wasm
open Types

let check body =
  Typing.check_module
    {
      types = [ { params = [ i32; i32 ]; results = [ i32 ] } ];
      funcs = [ { ftype = 0l; locals = []; body } ];
    }

let rejects name body =
  match check body with
  | () -> failwith (name ^ ": expected rejection")
  | exception Typing.Invalid _ -> ()

let divide = [ LocalGet 0l; LocalGet 1l; I32DivU ]
let zero = [ I32Const 0l ]

let branch local then_ else_ =
  [ LocalGet local; If (BlockTypeVal (Some i32), then_, else_) ]

let () =
  check (branch 1l divide zero);
  check ([ I32Const 1l; LocalSet 1l ] @ divide);
  rejects "unguarded division" divide;
  rejects "division in the else branch" (branch 1l zero divide);
  rejects "guard on dividend" (branch 0l divide zero);
  rejects "division after the join" (branch 1l zero zero @ (Drop :: divide));
  rejects "guard on a local before assignment"
    (branch 1l ([ I32Const 0l; LocalSet 1l ] @ divide) zero);
  rejects "assignment in one branch reaches the join"
    ([ I32Const 1l; LocalSet 1l ]
    @ branch 0l [ I32Const 0l; LocalSet 1l; I32Const 0l ] zero
    @ (Drop :: divide))
