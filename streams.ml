type 'a str = Cons of 'a * ('a stream) | Nil
and 'a stream = unit -> 'a str

exception Subscript
exception Empty

let head (s :'a stream) : 'a =
  match s () with
    Cons (hd,tl) -> hd
  | Nil -> raise Empty

let tail (s :'a stream) : 'a stream =
  match s () with
    Cons (hd,tl) -> tl
  | Nil -> raise Empty

let null (s : 'a stream) =
  match s () with
    Nil -> true
  | _ -> false

let rec take (n: int) (s: 'a stream) : 'a list =
  match n with
    n when n > 0 -> head s :: take (n - 1) (tail s)
  | 0 -> []
  | _ -> raise Subscript

let rec nth (n: int) (s: 'a stream) : 'a =
  match n with
    n when n > 0 -> nth (n - 1) (tail s)
  | 0 -> head s
  | _ -> raise Subscript

let rec map (f: 'a -> 'b) (s:'a stream) : 'b stream =
  fun () -> Cons (f (head s), map f (tail s))

let rec filter (s: 'a stream) (f: 'a -> bool) : 'a stream =
  if f (head s)
  then fun () -> Cons (head s, filter (tail s) f)
  else filter (tail s) f

let rec sieve (s: int stream) : int stream =
  fun () -> Cons(head s, sieve (filter (tail s) (fun x -> x mod (head s) <> 0)))

let rec fromn (n: int) = fun () -> Cons (n, fromn (n + 1))
let rec fib n m = fun () -> Cons (n, fib m (n+m))

(* implement the streams and functions below *)

let even : int -> bool = fun x -> (x mod 2 = 0)
let odd : int -> bool = fun x -> not (even x)

let squares : int stream = 
  map (fun x -> x * x) (fromn 1)

let fibs : int stream =
  fib 0 1

let evenFibs : int stream = 
  filter fibs even

let oddFibs : int stream = 
  filter fibs odd

let primes : int stream = 
  sieve (fromn 2)

let rec rev_zip_diff (s1: 'a stream)  (s2: 'b stream) (f : ('b * 'a) -> 'c) : ('b * 'a * 'c) stream =
  fun () ->
    match s1 (), s2() with
    | Cons (a, t1), Cons (b, t2) ->
      let c = f(b, a) in
      Cons ((b,a,c), rev_zip_diff t1 t2 f)
    | _ -> Nil

let rec printGenList l f : unit =
  match l with
  | [] -> ()
  | hd::tl -> f hd; printGenList tl f

let rec printList l f : unit =
  let oc = open_out f in
  printGenList l (fun x ->
    output_string oc (string_of_int x);
    output_string oc " ";
    );
    close_out oc

let rec printPairList l f : unit =
    let oc = open_out f in
    printGenList l (fun(a,b) ->
      output_string oc "(";
      output_string oc (string_of_int a);
      output_string oc ", ";
      output_string oc (string_of_int b);
      output_string oc ") ";
      );
    close_out oc