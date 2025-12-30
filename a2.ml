type types = Bool
    | Scalar
    | Vector of int


type expr =  
    T | F   (* Boolean constants *)
    | ConstS of float    (* Scalar constants *)
    | ConstV of float list    (* Vector constants *)
    | Add of expr * expr   (* overloaded — disjunction of two booleans or sum of  two scalars or sum of two vectors of the same dimension *)
    | Inv of expr     (* overloaded — negation of a boolean or additive inverse of  a scalar or additive inverse of a vector *)
    | ScalProd of expr * expr   (* overloaded — conjunction of two booleans or product of a scalar with another scalar or product of a scalar and a vector *)
    | DotProd of expr * expr  (* dot product of two vectors of the same dimension *)
    | Mag of expr   (* overloaded: absolute value of a scalar or magnitude of a vector *)
    | Angle of expr * expr  (* in radians, the angle between two vectors *)
    | IsZero of expr (* overloaded: checks if a boolean expression evaluates to F,  or if a given scalar is within epsilon of 0.0 or is the vector close — within epsilon on each coordinate —  to the zero vector *)
    | Cond of expr * expr * expr  (* "if_then_else" --  if the first expr evaluates to T then evaluate the second expr, else the third expr *)
    ;;

type vector = float list    
type values = B of bool |  S of float | V of vector
exception Wrong of expr;;
    
    
let create (n : int) (x : float) =
    if n < 1 then 
        raise (Wrong F)
    else 
        let rec create_rec (v : vector) (i : int) = 
            if i = 0 then 
                v 
            else 
                create_rec (x :: v) (i - 1)
        in create_rec [] n

let dim (v : vector) =
    let rec dim_rec (i : int) = function
        | [] -> i
        | _ :: t -> dim_rec (i + 1) t
    in dim_rec 0 v

let is_zero (v : vector) =
    let rec is_zero_rec = function
        | [] -> true
        | h :: t -> if (h > 1e-6 || h < -1e-6) then false else is_zero_rec t
    in is_zero_rec v

let unit (n : int) (j : int) =
    if j < 1 || j > n then 
        raise (Wrong F)
    else 
        let rec unit_rec (v : vector) (i : int) = 
            if i = 0 then 
                v 
            else 
                unit_rec ((if i = j then 1.0 else 0.0) :: v) (i - 1) 
        in unit_rec [] n

let scale (c : float) (v : vector) =
    List.map (fun x -> c *. x) v

let addv (v1 : vector) (v2 : vector) =
    if dim v1 <> dim v2 then 
        raise (Wrong F)
    else 
        let rec addv_rec (v1 : vector) (v2 : vector) =
            match v1, v2 with
            | [], [] -> []
            | h1 :: t1, h2 :: t2 -> (h1 +. h2) :: addv_rec t1 t2
            | _ -> raise (Wrong F)
        in addv_rec v1 v2

let dot_prod (v1 : vector) (v2 : vector) =
    if dim v1 <> dim v2 then 
        raise (Wrong F)
    else 
        let rec dot_prod_rec (s : float) (v1 : vector) (v2 : vector) =
            match v1, v2 with
            | [], [] -> s
            | h1 :: t1, h2 :: t2 -> dot_prod_rec (s +. (h1 *. h2)) t1 t2
            | _ -> raise (Wrong F)
        in dot_prod_rec 0.0 v1 v2

let inv (v : vector) = scale (-1.0) v

let length (v : vector) = 
    let rec length_rec (s : float) = function
        | [] -> sqrt s
        | h :: t -> length_rec (s +. (h *. h)) t
    in length_rec 0.0 v

let angle (v1 : vector) (v2 : vector) =
    let len1 = length v1 in
    let len2 = length v2 in
    if len1 = 0.0 || len2 = 0.0 then raise (Wrong F)
    else (acos ((dot_prod v1 v2) /. (len1 *. len2)));;



let rec type_of (e : expr) = 
    match e with
    | T -> Bool
    | F -> Bool
    | ConstS _ -> Scalar
    | ConstV v -> Vector (List.length v)
    | Add (e1, e2) -> 
        let t1 = type_of e1 in
        let t2 = type_of e2 in
        if t1 = t2 then t1
        else raise (Wrong e)
    | Inv e1 -> type_of e1
    | ScalProd (e1, e2) -> 
        let t1 = type_of e1 in
        let t2 = type_of e2 in
        (match t1, t2 with
        | Scalar, Scalar -> Scalar
        | Vector x, Scalar -> Vector x
        | Scalar, Vector x -> Vector x
        | Bool , Bool -> Bool
        | _ -> raise (Wrong e))
    | DotProd (e1, e2) -> 
        let t1 = type_of e1 in
        let t2 = type_of e2 in
        (match t1, t2 with
        | Vector x, Vector y -> if x = y then Scalar else raise (Wrong e)
        | _ -> raise (Wrong e))
    | Mag e1 -> (match type_of e1 with
        | Scalar -> Scalar
        | Vector _ -> Scalar
        | _ -> raise (Wrong e))
    | Angle (e1, e2) -> 
        let t1 = type_of e1 in
        let t2 = type_of e2 in
        (match t1, t2 with
        | Vector x, Vector y -> if x = y then Scalar else raise (Wrong e)
        | _ -> raise (Wrong e))
    | IsZero _ -> Bool
    | Cond (e1, e2, e3) -> 
        let t1 = type_of e1 in
        let t2 = type_of e2 in
        let t3 = type_of e3 in
        if t1 = Bool && t2 = t3 then t2
        else raise (Wrong e);;

let rec eval (e : expr) = match e with
    | T -> B true
    | F -> B false
    | ConstS x -> S x
    | ConstV v -> V v
    | Add (e1, e2) -> 
        let v1 = eval e1 in
        let v2 = eval e2 in
        (match v1, v2 with
        | S x, S y -> S (x +. y)
        | B x, B y -> B (x || y)
        | V x, V y -> V (addv x y)
        | _ -> raise (Wrong e))
    | Inv e1 -> 
        let v1 = eval e1 in
        (match v1 with
        | S x -> S (-. x)
        | V x -> V (inv x)
        | B x -> B (not x))
    | ScalProd (e1, e2) -> 
        let v1 = eval e1 in
        let v2 = eval e2 in
        (match v1, v2 with
        | S x, S y -> S (x *. y)
        | S x, V y -> V (scale x y)
        | V x, S y -> V (scale y x)
        | B x, B y -> B (x && y)
        | _ -> raise (Wrong e))
    | DotProd (e1, e2) ->
        let v1 = eval e1 in
        let v2 = eval e2 in
        (match v1, v2 with
        | V x, V y -> S (dot_prod x y)
        | _ -> raise (Wrong e))
    | Mag e
        -> let v = eval e in
        (match v with
        | S x -> S (abs_float x)
        | V x -> S (length x)
        | _ -> raise (Wrong e))
    | Angle (e1, e2) ->
        let v1 = eval e1 in
        let v2 = eval e2 in
        (match v1, v2 with
        | V x, V y -> S (angle x y)
        | _ -> raise (Wrong e))
    | IsZero e1 ->
        let v = eval e1 in
        (match v with
        | B x -> B (not x)
        | S x -> B (x < 1e-6 && x > -1e-6)
        | V x -> B (is_zero x))
    | Cond (e1, e2, e3) ->
        let v1 = eval e1 in
        let t2 = type_of e2 in
        let t3 = type_of e3 in
        if t2 = t3 then
            (match v1 with
            | B true -> eval e2
            | B false -> eval e3
            | _ -> raise (Wrong e))
        else raise (Wrong e);;
