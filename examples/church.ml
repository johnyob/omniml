external tt : 'a. 'a -> 'a -> 'a;;
external ids : 'b . 'b -> ((forall 'a . 'a -> 'a) -> 'b -> 'b) -> 'b;;
external pair : 'a 'b . 'a -> 'b -> (forall 'c . ('a -> 'b -> 'c) -> 'c);;
external map : 'a 'b . ('a -> 'b) ->
          (forall 'c . 'c -> ('a -> 'c -> 'c) -> 'c) ->
          (forall 'c . 'c -> ('b -> 'c -> 'c) -> 'c);;

external f : 'a . ((forall 'c. ('c -> 'c) -> 'c -> 'c) -> 'a) -> 'a;;
let f1 = map (fun f -> pair (f tt) (f 42)) ids;;

external choose : 'a. 'a -> 'a -> 'a;;
external id : 'a. 'a -> 'a;;

external f : 'a . ('a -> 'a) ->
             (forall 'c. 'c -> ('a -> 'c -> 'c) -> 'c) -> 'a;;
let a9 = f (choose id) ids;;

external k : 'a. 'a -> (forall 'c. 'c -> ('a -> 'c -> 'c) -> 'c) -> int;;
external xs : 'c. 'c ->
              ((
                (forall 'a. 'a -> 'a) ->
                (forall 'c . ((forall 'a. ('a -> 'a) -> 'a -> 'a) ->
                              (forall 'a. 'a -> 'a -> 'a) -> 'c) -> 'c)
               ) -> 'c -> 'c) -> 'c;;
external n42 : 'a. ('a -> 'a) -> 'a -> 'a;;
let a11 = k (fun f -> pair (f n42) (f tt)) xs;;

external head : 'a. (forall 'c . 'c -> ('a -> 'c -> 'c) -> 'c) -> 'a;;
external tail : 'a. (forall 'c . 'c -> ('a -> 'c -> 'c) -> 'c) ->
                    (forall 'c . 'c -> ('a -> 'c -> 'c) -> 'c);;
external single : 'a. 'a -> (forall 'c . 'c -> ('a -> 'c -> 'c) -> 'c);;
external cons : 'a. 'a ->
                    (forall 'c . 'c -> ('a -> 'c -> 'c) -> 'c) ->
                    (forall 'c . 'c -> ('a -> 'c -> 'c) -> 'c);;
external nil : 'a.(forall 'c . 'c -> ('a -> 'c -> 'c) -> 'c);;
external append : 'a. 
                    (forall 'c . 'c -> ('a -> 'c -> 'c) -> 'c) ->
                    (forall 'c . 'c -> ('a -> 'c -> 'c) -> 'c) ->
                    (forall 'c . 'c -> ('a -> 'c -> 'c) -> 'c);;
external inc : (forall 'c. ('c -> 'c) -> 'c -> 'c) ->
               (forall 'c. ('c -> 'c) -> 'c -> 'c);;
external poly :
  (forall 'a. 'a -> 'a) ->
  (forall 'c . ((forall 'a. ('a -> 'a) -> 'a -> 'a) ->
                (forall 'a. 'a -> 'a -> 'a) -> 'c) -> 'c)  
;;
external polys :
  (forall 'c . 'c -> ((forall 'a. 'a -> 'a) -> 'c -> 'c) -> 'c) ->
  (forall 'c . ((forall 'a. ('a -> 'a) -> 'a -> 'a) ->
                (forall 'a. 'a -> 'a -> 'a) -> 'c) -> 'c)  
;;

let b7 = map head (single ids);;

external lst : 'c. 'c -> ((forall 'a. int -> 'a -> 'a) -> 'c -> 'c) -> 'c;;
external k : 'a. 'a -> (forall 'c. 'c -> ('a -> 'c -> 'c) -> 'c) -> 'a;;
external h :  int -> (forall 'a. 'a -> 'a);;
let e1b = k (fun x -> h x) lst;;


let b1a = tail ids;;
let b1b = head ids;;

let b2 = cons id ids;;
let b3 = cons (fun x -> x) ids;;

let b4 = append (single inc) (single id);;
let b5 = append (single id) ids;;

let b6 = map poly (single id);;
let b7 = map head (single ids);;
let b8 = head ids tt;;

let f3 = map id ids;;
(* let f4_fail = (fun f -> pair (f n42) (f tt)) id;; *)
let f5 = fun f -> pair (f n42) n42;;
let f6 = choose nil ids;;
let f7 = head (choose nil ids);;

external f : 'a. (forall 'b. 'b -> (forall 'c . ('b -> 'a -> 'c) -> 'c)) -> 'a;;
let f9 = f (fun x -> pair x ids);;

external f : 'a. ((forall 'b. 'b -> 'b) -> 'a) -> 'a;;
let f10 = f (fun x -> ids);;

let f11a = polys (single id);;
external f : 'c 'd. ('c -> 'c -> (forall 'c . 'c -> ('d -> 'c -> 'c) -> 'c)) ->
             (forall 'nat. ('nat -> 'nat) -> 'nat -> 'nat);;
external g : 'b. (forall 'a . 'a -> 'a) -> 'b -> 
                  (forall 'c . 'c -> ('b -> 'c -> 'c) -> 'c);;
let f12 = f g;;
