open Types

exception Invalid of string

type symbol = Local of localidx | Temporary of int
type operand = { symbol : symbol; ty : valtype }
type path = Reachable of (symbol * predicate) list | Unreachable

type context = {
  types : functype list;
  funcs : functype list;
  locals : operand list;
  labels : resulttype list;
  return : resulttype option;
  path : path;
  next_temporary : int ref;
}

let empty =
  {
    types = [];
    funcs = [];
    locals = [];
    labels = [];
    return = None;
    path = Reachable [];
    next_temporary = ref 0;
  }

let lookup what (xs : 'a list) (i : int32) : 'a =
  let entry = Option.bind (Int32.unsigned_to_int i) (List.nth_opt xs) in
  match entry with
  | Some x -> x
  | None -> raise (Invalid (Printf.sprintf "unknown %s %lu" what i))

let context_of_module (m : module_) : context =
  {
    empty with
    types = m.types;
    funcs = List.map (fun (f : func) -> lookup "type" m.types f.ftype) m.funcs;
  }

let context_of_func (c : context) (f : func) : context =
  let ft = lookup "type" c.types f.ftype in
  let zero (b : numtype) = { base = b; refinement = Equal 0l } in
  let locals =
    List.mapi
      (fun index ty -> { symbol = Local (Int32.of_int index); ty })
      (ft.params @ List.map zero f.locals)
  in
  {
    c with
    locals;
    labels = [ ft.results ];
    return = Some ft.results;
    path = Reachable [];
    next_temporary = ref 0;
  }

let functype_of_blocktype (c : context) (bt : blocktype) : functype =
  match bt with
  | BlockTypeIdx x -> lookup "type" c.types x
  | BlockTypeVal None -> { params = []; results = [] }
  | BlockTypeVal (Some t) -> { params = []; results = [ t ] }

(* TODO: MAKE SURE TO ADJUST DROP WHEN SUPPORTING MORE TYPES *)
let type_of_instr (c : context) (i : instr) : functype =
  match i with
  | I32Const n ->
      { params = []; results = [ { base = I32; refinement = Equal n } ] }
  | LocalGet x -> { params = []; results = [ (lookup "local" c.locals x).ty ] }
  | LocalSet _ -> { params = [ i32 ]; results = [] }
  | I32DivU -> { params = [ i32; nonzero_i32 ]; results = [ i32 ] }
  | Call x -> lookup "function" c.funcs x
  | Drop -> { params = [ i32 ]; results = [] }
  | If (bt, _, _) ->
      let ft = functype_of_blocktype c bt in
      { ft with params = ft.params @ [ i32 ] }

let string_of_valtype (t : valtype) : string =
  let base = match t.base with I32 -> "i32" in
  match t.refinement with
  | True -> base
  | Equal n -> Printf.sprintf "{v:%s | v = %ld}" base n
  | NotEqual n -> Printf.sprintf "{v:%s | v <> %ld}" base n

let string_of_instr_type (t : functype) : string =
  let rt ts = "[" ^ String.concat " " (List.map string_of_valtype ts) ^ "]" in
  rt t.params ^ " -> " ^ rt t.results

let implies (p : predicate) (q : predicate) : bool =
  match (p, q) with
  | _, True -> true
  | Equal n, Equal m -> n = m
  | Equal n, NotEqual m -> n <> m
  | NotEqual n, NotEqual m -> n = m
  | (True | NotEqual _), Equal _ -> false
  | True, NotEqual _ -> false

let fresh_operand c ty =
  let id = !(c.next_temporary) in
  c.next_temporary := id + 1;
  { symbol = Temporary id; ty }

let entails c operand predicate =
  match c.path with
  | Unreachable -> true
  | Reachable facts ->
      implies operand.ty.refinement predicate
      || List.exists
           (fun (symbol, fact) ->
             symbol = operand.symbol && implies fact predicate)
           facts

let negate = function
  | Equal n -> Some (NotEqual n)
  | NotEqual n -> Some (Equal n)
  | True -> None

let assume c operand ~fact =
  match (c.path, negate fact) with
  | Unreachable, _ | _, None -> c
  | Reachable facts, Some negation ->
      if entails c operand negation then { c with path = Unreachable }
      else { c with path = Reachable ((operand.symbol, fact) :: facts) }

let check_sub c operand expected =
  if
    operand.ty.base <> expected.base
    || not (entails c operand expected.refinement)
  then
    raise
      (Invalid
         (Printf.sprintf "type mismatch: %s is not a subtype of %s"
            (string_of_valtype operand.ty)
            (string_of_valtype expected)))

let pop_operand c expected stack =
  match stack with
  | operand :: rest ->
      check_sub c operand expected;
      (operand, rest)
  | [] -> raise (Invalid "operand stack underflow")

let rec pop c expected stack =
  match expected with
  | [] -> ([], stack)
  | ty :: remaining ->
      let operand, stack = pop_operand c ty stack in
      let popped, rest = pop c remaining stack in
      (operand :: popped, rest)

let check_results c (stack : operand list) (results : resulttype) : unit =
  let final = List.rev stack in
  if List.length final <> List.length results then
    raise
      (Invalid
         (Printf.sprintf "expected %d result(s), body leaves %d"
            (List.length results) (List.length final)));
  List.iter2 (check_sub c) final results

let merge_locals c then_context else_context =
  match (then_context.path, else_context.path) with
  | Unreachable, _ -> else_context.locals
  | _, Unreachable -> then_context.locals
  | Reachable _, Reachable _ ->
      List.map2
        (fun left right ->
          if left.symbol = right.symbol then left
          else fresh_operand c { left.ty with refinement = True })
        then_context.locals else_context.locals

let rec check_instr c stack = function
  | LocalGet x -> (c, lookup "local" c.locals x :: stack)
  | LocalSet x ->
      let _ = lookup "local" c.locals x in
      let value, rest = pop_operand c i32 stack in
      let locals =
        List.mapi
          (fun index previous ->
            if Int32.of_int index = x then value else previous)
          c.locals
      in
      ({ c with locals }, rest)
  | If (bt, then_, else_) ->
      let ft = functype_of_blocktype c bt in
      let condition, stack = pop_operand c i32 stack in
      let params, rest = pop c (List.rev ft.params) stack in
      let branch = { c with labels = ft.results :: c.labels } in
      let then_context = assume branch condition ~fact:(NotEqual 0l) in
      let else_context = assume branch condition ~fact:(Equal 0l) in
      let then_context = check_block then_context params ft.results then_ in
      let else_context = check_block else_context params ft.results else_ in
      let locals = merge_locals c then_context else_context in
      ( { c with locals },
        List.rev_append (List.map (fresh_operand c) ft.results) rest )
  | instr ->
      let ft = type_of_instr c instr in
      let _, rest = pop c (List.rev ft.params) stack in
      (c, List.rev_append (List.map (fresh_operand c) ft.results) rest)

and check_block c params results body =
  let c, stack =
    List.fold_left
      (fun (c, stack) instr -> check_instr c stack instr)
      (c, params) body
  in
  check_results c stack results;
  c

let check_func (c : context) (f : func) : unit =
  let c = context_of_func c f in
  let results = Option.get c.return in
  ignore (check_block c [] results f.body)

let check_module (m : module_) : unit =
  let c = context_of_module m in
  List.iter (check_func c) m.funcs
