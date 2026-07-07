
(* (** A simple abstract machine for executing programs compiled from
    MiniML or a similar purely functional language. *)


(** The abstract machine is built from frames environments and stacks.

    A frame is a list of machine instructions, usually representing
    the body of a function or a branch of conditional statement.

    An environment is a mapping from variable names to machine values.
    A machine value is an integer, a boolean value, or a closure. A
    closure represents a compiled function and is a triple
    [(x,frm,env)] where [x] is the name of the function argument,
    [frm] is the frame representing the function body, and [env] is
    the environment of variables that can be accessed by the function
    body.

    The state of the machine is described by a triple [(f,s,e)] where
    [f] is a stack of frames, [s] is a stack of machine values, and
    [e] is a stack of environments. At each step the machine executes
    the first instruction of the first frame from [f].
*)

(** The datatype of variable names. A more efficient implementation
    would use de Bruijn indices but we want to keep things simple. *)
type name = Syntax.name **)







type name = Syntax.name

(** Machine values. *)
type mvalue =
  | MInt of int                        (** Integer *)
  | MBool of bool                      (** Boolean value *)
  | MClosure of name * frame * environ (** Closure *)

(** There are two kinds of machine instructions. *)
and instr =
  | IMult                           (** multiplication *)
  | IAdd                            (** addition *)
  | ISub                            (** subtraction *)
  | IDiv                            (** division *)
  | IEqual                          (** equality *)
  | ILess                           (** less than *)
  | IVar of name                    (** push value of variable *)
  | IInt of int                     (** push integer constant *)
  | IBool of bool                   (** push boolean constant *)
  | IClosure of name * name * frame (** push closure *)
  | IBranch of frame * frame        (** branch *)
  | ICall                           (** execute a closure *)
  | IPopEnv                         (** pop environment *)
  | IRaise of Syntax.exception_name
  (* ADD 'frame *' RIGHT HERE -> *)
  | IHandle of frame * (Syntax.exception_name * frame) list
  | IPopHandler

(** A frame is a list (stack) of instructions *)
and frame = instr list

(** An environment is an association list mapping names to values *)
and environ = (name * mvalue) list

(** A stack of machine values *)
and stack = mvalue list

(** A handler saves the machine state so we can restore it if an exception occurs. *)
and handler_context = (Syntax.exception_name * frame) list * frame list * stack * environ list

(** Exception indicating a runtime error *)
exception Machine_error of string

(** Report a runtime error *)
let error msg = raise (Machine_error msg)

(** Convert a machine value to string *)
let string_of_mvalue = function
  | MInt k -> string_of_int k
  | MBool b -> string_of_bool b
  | MClosure _ -> "<fun>" 

let lookup x = function
  | env::_ -> (try List.assoc x env with Not_found -> error ("unknown " ^ x))
  | _ -> error ("unknown" ^ x)

let pop = function
  | [] -> error "empty stack"
  | v::s -> (v, s)

let pop_bool = function
  | MBool b :: s -> (b, s)
  | _ -> error "bool expected"

let pop_app = function
  | v :: MClosure (x, f, e) :: s -> (x, f, e, v, s)
  | _ -> error "value and closure expected"

let mult = function
  | (MInt x) :: (MInt y) :: s -> MInt (y * x) :: s
  | _ -> error "int and int expected in mult"

let add = function
  | (MInt x) :: (MInt y) :: s -> MInt (y + x) :: s
  | _ -> error "int and int expected in add"

let sub = function
  | (MInt x) :: (MInt y) :: s -> MInt (y - x) :: s
  | _ -> error "int and int expected in sub"

let equal = function
  | (MInt x) :: (MInt y) :: s -> MBool (y = x) :: s
  | _ -> error "int and int expected in equal"

let less = function
  | (MInt x) :: (MInt y) :: s -> MBool (y < x) :: s
  | _ -> error "int and int expected in less"

(** Notice we now pass `handlers` through the machine state! *)
let exec instr frms stck envs handlers =
  match instr with
    (* Arithmetic *)
    | IMult  -> (frms, mult stck, envs, handlers)
    | IAdd   -> (frms, add stck, envs, handlers)
    | ISub   -> (frms, sub stck, envs, handlers)
    | IDiv   -> 
        (match stck with
        | MInt 0 :: MInt _ :: _ -> 
            (* Inject an exception instead of letting OCaml crash *)
            ([IRaise Syntax.DivisionByZero] :: frms, stck, envs, handlers)
        | MInt x :: MInt y :: s -> 
            (frms, MInt (y / x) :: s, envs, handlers)
        | _ -> error "int and int expected in div")
    | IEqual -> (frms, equal stck, envs, handlers)
    | ILess  -> (frms, less stck, envs, handlers)
    (* Pushing values onto stack *)
    | IVar x  -> (frms, (lookup x envs) :: stck, envs, handlers)
    | IInt k  -> (frms, (MInt k) :: stck, envs, handlers)
    | IBool b -> (frms, (MBool b) :: stck, envs, handlers)
    | IClosure (f, x, frm) ->
        (match envs with
         | env :: _ ->
             let rec c = MClosure (x, frm, (f,c) :: env) in
             (frms, c :: stck, envs, handlers)
         | [] -> error "no environment for a closure")
    (* Control instructions *)
    | IBranch (f1, f2) ->
        let (b, stck') = pop_bool stck in
        ((if b then f1 else f2) :: frms, stck', envs, handlers)
    | ICall ->
        let (x, frm, env, v, stck') = pop_app stck in
        (frm :: frms, stck', ((x,v) :: env) :: envs, handlers)
    | IPopEnv ->
        (match envs with
         | [] -> error "no environment to pop"
         | _ :: envs' -> (frms, stck, envs', handlers))
    

    | IHandle (body, hs) ->
        (* snapshot captures the continuation (frms), NOT the try block *)
        let snapshot = (hs, frms, stck, envs) in
        (* Put the try block (body) on top of the stack to execute it *)
        (body :: frms, stck, envs, snapshot :: handlers)
    
    | IPopHandler ->
        (* The try block succeeded without crashing, throw away the handler *)
        (match handlers with
         | _ :: rest -> (frms, stck, envs, rest)
         | [] -> error "no handler to pop")
    
    | IRaise ex ->
        let rec find_handler = function
          | [] -> error "Uncaught exception!"
          | (hs, saved_frms, saved_stck, saved_envs) :: rest_handlers ->
              (try
                 let handler_body = List.assoc ex hs in
                 (handler_body :: saved_frms, saved_stck, saved_envs, rest_handlers)
               with Not_found ->
                 find_handler rest_handlers)
        in
        find_handler handlers

(** [run frm env] executes the frame [frm] in environment [env]. *)
let run frm env =
  let rec loop = function
    | ([], [v], _, []) -> v
    (* Unpack 4-tuple and pass handlers down into exec *)
    | ((i::is) :: frms, stck, envs, handlers) -> loop (exec i (is::frms) stck envs handlers)
    | ([] :: frms, stck, envs, handlers) -> loop (frms, stck, envs, handlers)
    | _ -> error "illegal end of program"
  in
    (* Start with an empty handler stack: [] *)
    loop ([frm], [], [env], [])