(*******************************************************************************
 * @file           : OCaml Main File
 * @author         : Miles Bollin
 * @brief          : Interpreter project 23 Nov 25
 *******************************************************************************)
(*          define data types and other basic interpreter units         *)
type value =
  | Int of int
  | Float of float
  | Bool of bool
  | Error
  | Unit
  | String of string
  | Name of string

type stack = value list
type frames = stack list

(* Closure/value_closure represent function blocks and associated values*)
type closure = {
  c_env : environment;
  c_param : string;
  c_body : string list;
  c_inout : bool;
}

and value_closure =
  | Vval of value
  | Vclos of closure

and environment = (string * value_closure) list list
let empty_environment : environment = [[]]  (*global scope*)

(* Environment utility functions *)

(* Look up a name in an environment; search from top down*)
let lookUp name envir : value_closure option =
  let rec search scopes =
    match scopes with
    | [] -> None
    | scope::rest ->
        (match List.assoc_opt name scope with
         | Some v -> Some v
         | None -> search rest)
  in
  search envir

  (* Bind value/closure to the top scope*)
let bind_top_scope (name: string) (v: value_closure) (envir: environment) =
  match envir with
  | [] -> [[(name, v)]]
  | top :: rest -> ((name, v):: List.remove_assoc name top)::rest

let push_empty_scope (envir: environment) : environment =
  [] :: envir

let push_scope (scope: (string * value_closure) list) (envir: environment) : environment =
  scope :: envir

let pop_scope (envir: environment) : (environment * (string * value_closure) list) =
  match envir with
  | top :: rest -> (rest, top)
  | [] -> ([], [])


(* Stack frame functions*)
let init_frames : frames = [[]]

let get_frame (fr: frames) : stack =
  match fr with
  | f :: _ -> f
  | [] -> []

let set_frame (fr: frames) (fnew : stack) : frames =
  match fr with
  | _ :: rest -> fnew :: rest
  | [] -> [fnew]

let push_frame (fr: frames) : frames = [] :: fr

let pop_frame (fr: frames) : (frames * stack) =
  match fr with
  | [] -> ([], [])
  | f :: rest -> (rest, f)

(* push/pop will add/remove a value from the top of the current frame stack *)
let push_val (fr: frames) (v: value) : frames =
  let top = get_frame fr in
  set_frame fr (v :: top)
let pop_val (fr: frames) : (frames * value option) =
  let top = get_frame fr in
  match top with
  | [] -> (fr, None)
  | h :: t -> (set_frame fr t, Some h)


(* element utilities *)
(* retrive the value assigned to a Name *)
let unit_val (v: value) (envir: environment) : value =
  match v with
  | Name name ->
      (match lookUp name envir with
       | Some (Vval v') -> v'
       | _ -> Name name)
  | _ -> v

(* convert a value (stack element) to a string *)
let string_of_value = function
  | Int n -> string_of_int n
  | Float n -> string_of_float n
  | Bool true -> ":true:"
  | Bool false -> ":false:"
  | Error -> ":error:"
  | Unit -> ":unit:"
  | String s -> s
  | Name n -> n

(* check if an element is a Name value*)
let is_valid_name s =
  let is_letter c = (Char.code c >= 65 && Char.code c <= 90) || (Char.code c >= 97 && Char.code c <= 122) in
  let is_digit c = Char.code c >= 48 && Char.code c <= 57 in
  let is_valid_char c = is_letter c || is_digit c || c = '_' in
  String.length s > 0 &&
  (is_letter s.[0] || s.[0] = '_') &&
  String.for_all is_valid_char s

(* converts a string into an interpreter value *)
let parse_value s =
  let s = String.trim s in
  match s with
  | ":true:" -> Bool true
  | ":false:" -> Bool false
  | ":error:" -> Error
  | ":unit:" -> Unit
  | _ when String.length s >= 2 && s.[0] = '"' && s.[String.length s - 1] = '"' ->
      String (String.sub s 1 (String.length s - 2))
  | _ ->
      try Int (int_of_string s)
      with Failure _ ->
        try Float (float_of_string s)
        with Failure _ ->
          if is_valid_name s then Name s else Error


(* Define command functions *)
let push (v: string) (stack: stack) : stack =
  let value = parse_value v in
  match value with
  | Name n -> Name n ::stack
  | Error -> Error :: stack
  | value -> value :: stack

let pop = function
  | [] -> Error::[]
  | _::tl -> tl

let add s envir = (* Int and Float addition logic;    Return Error if non_int or float is added, no elements exist, or only 1 element exist *)
  match s with
  | a::b::rest ->
      let a' = unit_val a envir in
      let b' = unit_val b envir in
      (match a', b' with
       | Int x, Int y -> Int (y + x)::rest
       | Int x, Float y -> Float (y +. float_of_int x)::rest
       | Float x, Int y -> Float (float_of_int y +. x)::rest
       | Float x, Float y -> Float (y +. x)::rest
       | _ -> Error::a::b::rest)
  | [a] -> Error::[a]
  | [] -> [Error]

let sub s envir = (* Int and Float subtraction logic;    Return Error if non_int or float is used, no elements exist, or only 1 element exist *)
  match s with
  | a::b::rest ->
      let a' = unit_val a envir in
      let b' = unit_val b envir in
      (match a', b' with
       | Int x, Int y -> Int (y - x)::rest
       | Int x, Float y -> Float (y -. float_of_int x)::rest
       | Float x, Int y -> Float (float_of_int y -. x)::rest
       | Float x, Float y -> Float (y -. x)::rest
       | _ -> Error::a::b::rest)
  | [a] -> Error::[a]
  | [] -> [Error]

let mult s envir = (* Int and Float multiplication logic;    Return Error if non_int or float is used, no elements exist, or only 1 element exist *)
  match s with
  | a::b::rest ->
      let a' = unit_val a envir in
      let b' = unit_val b envir in
      (match a', b' with
       | Int x, Int y -> Int (y * x)::rest
       | Int x, Float y -> Float (y *. float_of_int x)::rest
       | Float x, Int y -> Float (float_of_int y *. x)::rest
       | Float x, Float y -> Float (y *. x)::rest
       | _ -> Error::a::b::rest)
  | [a] -> Error::[a]
  | [] -> [Error]

let div s envir = (* Int and Float divide logic;    Return Error if non_int or float is used, divide by 0, no elements exist, or only 1 element exist *)
  match s with
  | a::b::rest ->
      let a' = unit_val a envir in
      let b' = unit_val b envir in
      (match a', b' with
       | Int x, Int y -> if x = 0 then Error::a::b::rest else Int (y / x)::rest
       | Int x, Float y -> if x = 0 then Error::a::b::rest else Float (y /. float_of_int x)::rest
       | Float x, Int y -> if x = 0.0 then Error::a::b::rest else Float (float_of_int y /. x)::rest
       | Float x, Float y -> if x = 0.0 then Error::a::b::rest else Float (y /. x)::rest
       | _ -> Error::a::b::rest)
  | [a] -> Error::[a]
  | [] -> [Error]

let rem s envir =  (* Int and Float modulo (remainder) logic;    Return Error if non_int or float is used, divide by 0, no elements exist, or only 1 element exist *)
  match s with
  | a::b::rest ->
      let a' = unit_val a envir in
      let b' = unit_val b envir in
      (match a', b' with
       | Int x, Int y -> if x = 0 then Error::a::b::rest else Int (y mod x)::rest
       | Int x, Float y -> if x = 0 then Error::a::b::rest else Float (mod_float y (float_of_int x))::rest
       | Float x, Int y -> if x = 0.0 then Error::a::b::rest else Float (mod_float (float_of_int y) x)::rest
       | Float x, Float y -> if x = 0.0 then Error::a::b::rest else Float (mod_float y x)::rest
       | _ -> Error::a::b::rest)
  | [a] -> Error::[a]
  | [] -> [Error]

let sign = function (* invert number *)
  | Int a::rest -> Int(-a)::rest
  | Float a::rest -> Float(-.a)::rest
  | a::rest -> Error::a::rest
  | [] -> [Error]

let swap = function (* Swap elements *)
  | a::b::rest -> b::a::rest
  | [a] -> Error::[a]
  | [] -> [Error]

let toString (fr: frames) (_envir: environment) : frames =  (* converts a value to a string *)
  let top = get_frame fr in
  match top with
  | [] -> set_frame fr [Error]
  | v::rest ->
    set_frame fr (String (string_of_value v):: rest)

let println (fr:frames) (envir: environment) oc : frames =  (*pop and print the top element from a stack*)
  let fr' = toString fr envir in
  let top = get_frame fr' in
  match top with
  | String s :: rest ->
     Printf.fprintf oc "%s\n" s; flush oc;
    set_frame fr' rest
  | [] ->
    Printf.fprintf oc ":error:\n"; flush oc;
    set_frame fr [Error]
  | _ -> Printf.fprintf oc ":error:\n"; flush oc;
    fr'

let cat s envir = (* concatenate two strings; Error if non-string, 1 or fewer elements *)
  match s with
  | a::b::rest ->
      let a' = unit_val a envir in
      let b' = unit_val b envir in
      (match a', b' with
       | String x, String y -> String (y ^ x)::rest
       | _ -> Error::a::b::rest)
  | [a] -> a::[Error]
  | [] -> [Error]

(* Logical operators *)
let and_ s envir =  
  match s with
  | a::b::rest ->
      let a' = unit_val a envir in
      let b' = unit_val b envir in
      (match a', b' with
       | Bool x, Bool y -> Bool (y && x)::rest
       | _ -> Error::a::b::rest)
  | [a] -> a::[Error]
  | [] -> [Error]

let or_ s envir =
  match s with
  | a::b::rest ->
      let a' = unit_val a envir in
      let b' = unit_val b envir in
      (match a', b' with
       | Bool x, Bool y -> Bool (y || x)::rest
       | _ -> Error::a::b::rest)
  | [a] -> a::[Error]
  | [] -> [Error]

let not_ s envir =
  match s with
  | a::rest ->
      let a' = unit_val a envir in
      (match a' with
       | Bool x -> Bool (not x)::rest
       | _ -> Error::a::rest)
  | [] -> [Error]

let equal s envir =
  match s with
  | a::b::rest ->
      let a' = unit_val a envir in
      let b' = unit_val b envir in
      (match a', b' with
       | Int x, Int y -> Bool (y = x)::rest
       | Float x, Float y -> Bool (y = x)::rest
       | Int x, Float y -> Bool (y = float_of_int x)::rest
       | Float x, Int y -> Bool (float_of_int y = x)::rest
       | _ -> Error::a::b::rest)
  | [a] -> a::[Error]
  | [] -> [Error]

let lessThan s envir =
  match s with
  | a::b::rest ->
      let a' = unit_val a envir in
      let b' = unit_val b envir in
      (match a', b' with
       | Int x, Int y -> Bool (y < x)::rest
       | Float x, Float y -> Bool (y < x)::rest
       | Int x, Float y -> Bool (y < float_of_int x)::rest
       | Float x, Int y -> Bool (float_of_int y < x)::rest
       | _ -> Error::a::b::rest)
  | [a] -> a::[Error]
  | [] -> [Error]

let if_ s envir =
  match s with
  | x::y::z::rest ->
      let state = unit_val z envir in
      let f_val = unit_val y envir in
      let t_val = unit_val x envir in
      (match state with
       | Bool true -> t_val::rest
       | Bool false -> f_val::rest
       | _ -> Error::x::y::z::rest)
  | _ -> Error::s

(* update the value assigned to a name *)
let rec update_name (v: value) (env: environment) : value option =
  match v with
  | Name n ->
    (match lookUp n env with
    | Some (Vval v') -> update_name v' env
    | Some (Vclos _) -> None
    | None -> None)
  | _ -> Some v

(* bind a name and value together as a Unit *)
let assign (s: stack) (envir: environment) : (stack * environment) =
  match s with
  | value :: Name name :: rest ->
      let resolved_opt =
        match value with
        | Name n ->
            (match lookUp n envir with
             | Some (Vval v) -> Some v
             | _ -> None)
        | _ -> Some value
      in
      (match resolved_opt with
       | None -> (Error :: s, envir)   (* assignment from unbound name -> error, no env change *)
       | Some resolved ->
           let rec update scopes =
             match scopes with
             | [] -> [[(name, Vval resolved)]]
             | scope :: rest ->
                 if List.exists (fun (n, _) -> n = name) scope then
                   ((name, Vval resolved) :: List.remove_assoc name scope) :: rest
                 else
                   scope :: update rest
           in
           (Unit :: rest, update envir))
  | _ -> (Error :: s, envir)


(* Function Definitions *)
(* Standard function block that returns the the value from the top of its own stack when called*)
let define_fun name param body env : environment =
  let top_temp = List.rev env |> List.rev |> List.tl |> List.rev in
  let clos = { c_env = top_temp; c_param = param; c_body = body; c_inout = false} in
  bind_top_scope name (Vclos clos) env

(* In/Out function that changes the value bound to a name*)
(*DOES NOT CURRENTLY WORK*)
let define_inout_fun name param body env : environment =
  let clos_temp = bind_top_scope name (Vclos { c_env = []; c_param = param; c_body = body; c_inout = true}) env in
  let clos = { c_env = clos_temp; c_param = param; c_body = body; c_inout = true} in
  bind_top_scope name (Vclos clos) env


(* execute command logic *)
let rec execute_cmd (cmd: string) (fr_envir: frames * environment) (oc: out_channel) : (frames * environment) =
  let (fr, envir) = fr_envir in
  let tokens = String.split_on_char ' ' (String.trim cmd) in
  match tokens with
  | "push"::rest ->
      let element = String.concat " " rest |> String.trim in
      let top = get_frame fr in
      let new_top = push element top in
      (set_frame fr new_top, envir)
  | ["pop"] ->
      let top = get_frame fr in
      let new_top = pop top in
      (set_frame fr new_top, envir)
  | ["add"] ->
      let top = get_frame fr in
      (set_frame fr (add top envir), envir)
  | ["sub"] ->
      let top = get_frame fr in
      (set_frame fr (sub top envir), envir)
  | ["mult"] ->
      let top = get_frame fr in
      (set_frame fr (mult top envir), envir)
  | ["div"] ->
      let top = get_frame fr in
      (set_frame fr (div top envir), envir)
  | ["rem"] ->
      let top = get_frame fr in
      (set_frame fr (rem top envir), envir)
  | ["sign"] ->
      let top = get_frame fr in
      (set_frame fr (sign top), envir)
  | ["swap"] ->
      let top = get_frame fr in
      (set_frame fr (swap top), envir)
  | ["toString"] -> (toString fr envir, envir)
  | ["println"] -> (println fr envir oc, envir) (*(println fr oc, envir)*)
  | ["cat"] ->
      let top = get_frame fr in
      (set_frame fr (cat top envir), envir)
  | ["and"] ->
      let top = get_frame fr in
      (set_frame fr (and_ top envir), envir)
  | ["or"] ->
      let top = get_frame fr in
      (set_frame fr (or_ top envir), envir)
  | ["not"] ->
      let top = get_frame fr in
      (set_frame fr (not_ top envir), envir)
  | ["equal"] ->
      let top = get_frame fr in
      (set_frame fr (equal top envir), envir)
  | ["lessThan"] ->
      let top = get_frame fr in
      (set_frame fr (lessThan top envir), envir)
  | "assign":: _ ->
      let top = get_frame fr in
      let (new_top, new_envir) = assign top envir in
      (set_frame fr new_top, new_envir)
  | ["if"] ->
      let top = get_frame fr in
      (set_frame fr (if_ top envir), envir)
  | ["call"] ->   (* handles call commands: Need to break this out into its own function*)
    let (fr_after_arg, arg_opt) = pop_val fr in
    (match arg_opt with
    | None -> (push_val fr Error, envir)
    | Some arg ->
        let (fr_after_pop, fn_opt) = pop_val fr_after_arg in
        (match fn_opt with
        | None -> (push_val fr Error, envir)
        | Some fn ->
            let clos_opt =
              match fn with
              | Name name ->
                  (match lookUp name envir with
                  | Some (Vclos c) -> Some c
                  | _ -> None)
              | _ -> None
            in
            match clos_opt with
            | None -> (push_val fr Error, envir)
            | Some clos ->
                let arg_binding : value_closure =
                  if clos.c_inout then
                    match arg with
                    | Name nm -> Vval (Name nm)
                    | _ -> Vval (arg)
                  else
                    (match arg with
                    | Name nm ->
                      (match lookUp nm envir with
                      | Some (Vval v) -> Vval v
                      | _ -> Vval arg)
                    | _ -> Vval arg)
                    in
                let call_env =  (*push new scope for function call*)
                    push_scope [ (clos.c_param, arg_binding) ] clos.c_env in
                let call_frames = push_frame fr_after_pop in
                let (after_frames, _after_env, _) = execute_stack (call_frames, call_env) clos.c_body oc in
                let envir_inout =
                  if clos.c_inout then
                    match arg with
                    | Name nm ->
                      (match lookUp clos.c_param call_env with
                      | Some (Vval v_inner) ->
                        (match update_name v_inner call_env with
                        | Some fv -> bind_top_scope nm (Vval fv) envir
                        | None -> envir)
                      | _ -> envir)
                    | _ -> envir
                  else envir
                in            
                let (rest_frames, fn_frame) = pop_frame after_frames in
                let result =
                  match fn_frame with
                  | String ":return:" :: v :: _ -> v
                  | String ":return:" :: [] -> Unit
                  | v :: _ -> v
                  | [] -> Unit
                in
                let caller_frames =
                  match rest_frames with
                  | [] -> [[result]]
                  | top :: rest -> (result :: top) :: rest
                in
                (caller_frames, envir_inout)))
  | ["return"] ->
      let top = get_frame fr in
      (set_frame fr (String ":return:" :: top), envir)
  | ["quit"] -> (fr, envir)
  | _ -> (push_val fr Error, envir)

(* run through and execute a list of commands / builds function and let...end blocks*)
and execute_stack (frames_env: frames * environment) (cmds: string list) (oc: out_channel) : (frames * environment * string list) =
  let (fr, envir) = frames_env in
  let rec loop (fr_cur, env_cur) remaining =
    match remaining with
    | [] -> (fr_cur, env_cur, [])
    | cmd::rest ->
        let trim_cmd = String.trim cmd in
        if trim_cmd = "" then loop (fr_cur, env_cur) rest
        else
          let part = String.split_on_char ' ' trim_cmd in
          match part with
          | ["fun"; fname; param] ->
              let (body, remaining_after_fun) = fun_body rest [] in
              let new_env = define_fun fname param body env_cur in
              let new_fr = set_frame fr_cur (Unit :: get_frame fr_cur) in
              loop (new_fr, new_env) remaining_after_fun
          | ["inOutFun"; fname; param] ->
              let (body, remaining_after_fun) = fun_body rest [] in
              let new_env = define_inout_fun fname param body env_cur in
              let new_fr = set_frame fr_cur (Unit :: get_frame fr_cur) in
              loop (new_fr, new_env) remaining_after_fun
          | "let" :: _ ->
              let (fr_after, env_after, rem_after) = execute_block (fr_cur, env_cur) rest oc in
              loop (fr_after, env_after) rem_after
          | _ ->
              let (fr_new, env_new) = execute_cmd trim_cmd (fr_cur, env_cur) oc in
              let top = get_frame fr_new in
              (match top with
               | String ":return:" :: _ -> (fr_new, env_new, rest)
               | _ -> loop (fr_new, env_new) rest)
  in
  loop (fr, envir) cmds

(* execute the commands of a code blocks *)
(* !! look into combining execute_stack and _block to reduce redudency !! *)
and execute_block ((fr, envir) : frames * environment) (cmds : string list) (oc: out_channel) : (frames * environment * string list) =
  let fr_block = push_frame fr in
  let envir_block = push_empty_scope envir in
  let rec loop_block (fr_b, env_b) remaining =
    match remaining with
    | [] -> (fr_b, env_b, [])
    | cmd :: rest ->
        let t = String.trim cmd in
        if t = "" then loop_block (fr_b, env_b) rest
        else if t = "end" then
          let (frames_after_pop, block_frame) = pop_frame fr_b in
          let (env_after_pop, _) = pop_scope env_b in
          let ret_val =
            match block_frame with
            | v :: _ -> v
            | [] -> Error
          in
          let caller_frames =
            match frames_after_pop with
            | [] -> [ [ ret_val ] ]
            | top :: rest -> (ret_val :: top) :: rest
          in
          (caller_frames, env_after_pop, rest)
        else
          let part = String.split_on_char ' ' t in
          match part with
          | ["fun"; fname; param] ->
              let (body, rem) = fun_body rest [] in
              let env_fun = define_fun fname param body env_b in
              let fr_unit = set_frame fr_b (Unit :: (get_frame fr_b)) in
              loop_block (fr_unit, env_fun) rem
          | "let" :: _ ->
              let (fr_after_nested, env_after_nested, remaining_after_nested) =
                execute_block (fr_b, env_b) rest oc
              in
              loop_block (fr_after_nested, env_after_nested) remaining_after_nested
          | _ ->
              let (fr_new, env_new) = execute_cmd t (fr_b, env_b) oc in
              loop_block (fr_new, env_new) rest
  in
  loop_block (fr_block, envir_block) cmds

  (* extract the function body *)
and fun_body (cmds: string list) (acc: string list) : (string list * string list) =
  match cmds with
  | [] -> (List.rev acc, [])
  | cmd::rest ->
      if String.trim cmd = "funEnd" then (List.rev acc, rest)
      else fun_body rest (cmd::acc)

(*read an input file and apply the interpreter logic to the read in commands. Output any printed elements to a text file *)
(* interpreter ("inputFile", "outputFile");;*)
let interpreter ((input: string), (output: string)) : unit =
  let ic = open_in input in
  let oc = open_out output in
  let rec loop_read acc =
    try
      let l = input_line ic in loop_read (l :: acc)
    with End_of_file -> List.rev acc
  in
  let ls_str = loop_read [] in
  let (_final_fr, _final_env, _) = execute_stack (init_frames, empty_environment) ls_str oc in
  close_in ic;
  close_out oc
;;

(*  Testing purposes only
 interpreter ("input1-1.txt", "output.txt");;
*)


(************************************************************************************)
(*proj 1 notes to self:
  biggest issue was stack order for error states, need to pay better attention to order described in the project details
  read in file is a mod'd version of the provided code from pangram
  DO NOT OVERTHINK HOW TO DO THINGS
  all part 1 test performed completed with 0 error after slight code changes to error handling
  NEED TO DETERMINE IF ALL PROVIDED FUNCTIONS ARE REQ'D OR CAN BE COMBINED*)
  (*proj2 testing notes: double check how pushing names works (duplicates allowed)
        implementing one function at a time and then testing that function was slower and required refactoring for some parts of code
          !!!!Still better than all at once the time waste may be worth it in order to test functions as they are completed*)
  (*part 3 notes: inOutFun just doesn't work. May have to accept that I did not get this part done correctly
    !!! No more part 3 fixes, I keep breaking other functionallity, need to fix whatever I did to break functions*)
 
  (*TODO:

      *)

(*******************TESTING NOTES***************************************
    inOutFun can take in a value, assign it to the parameter name but cannot assign the new value back to the global variable
 part 3 
  - test 3 fails: wrong call return (should be 0) 
    theta is being assigned 90 and all internal code seems to work find but I xan't figure out how to assign this value back to X
  - test 4 fails: wrong final val (should be 21)
  - test 7 fail: should be 4 
  - test 8 fail: should return 2: inOutFun not bringin and assign values properly
*)