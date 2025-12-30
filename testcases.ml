open A2
let%test "type_of T" = (type_of T = Bool)
let%test "type_of F" = (type_of F = Bool)

let%test "type_of (Add(T,T))" = (type_of (Add(T,T)) = Bool)
let%test "type_of (Add(ConstS 1.0, ConstS 2.0))" = (type_of (Add(ConstS 1.0, ConstS 2.0)) = Scalar)
let%test "type_of (Add(ConstV [1.0], ConstV [2.0]))" = (type_of (Add(ConstV [1.0], ConstV [2.0])) = Vector 1)
let%test "type_of (Add(ConstS 5.0, F)) raises Wrong" = 
  (try let _ = type_of (Add(ConstS 5.0, F)) in false with Wrong _ -> true | _ -> false)
let%test "type_of (Add(ConstV [5.0], ConstS 2.0)) raises Wrong" = 
  (try let _ = type_of (Add(ConstV [5.0], ConstS 2.0)) in false with Wrong _ -> true | _ -> false)

let%test "type_of (Inv(T))" = (type_of (Inv(T)) = Bool)
let%test "type_of (Inv(ConstS 5.0))" = (type_of (Inv(ConstS 5.0)) = Scalar)
let%test "type_of (Inv(ConstV [5.0]))" = (type_of (Inv(ConstV [5.0])) = Vector 1)

let%test "type_of (ScalProd(T,F))" = (type_of (ScalProd(T,F)) = Bool)
let%test "type_of (ScalProd(ConstS 2.0, ConstS 3.0))" = (type_of (ScalProd(ConstS 2.0, ConstS 3.0)) = Scalar)
let%test "type_of (ScalProd(ConstV [1.0], ConstS 2.0))" = (type_of (ScalProd(ConstV [1.0], ConstS 2.0)) = Vector 1)
let%test "type_of (ScalProd(ConstS 5.0, F)) raises Wrong" = 
  (try let _ = type_of (ScalProd(ConstS 5.0, F)) in false with Wrong _ -> true | _ -> false)
let%test "type_of (ScalProd(ConstS 5.0, ConstV [1.0; 2.0; 3.0]))" = (type_of (ScalProd(ConstS 5.0, ConstV [1.0; 2.0; 3.0])) = Vector 3)
let%test "type_of (ScalProd(ConstV [1.0; 2.0; 3.0], ConstS 5.0))" = (type_of (ScalProd(ConstV [1.0; 2.0; 3.0], ConstS 5.0)) = Vector 3)
let%test "type_of (ScalProd(T, ConstV [1.0; 2.0; 3.0])) raises Wrong" = 
  (try let _ = type_of (ScalProd(T, ConstV [1.0; 2.0; 3.0])) in false with Wrong _ -> true | _ -> false)

let%test "type_of (DotProd(ConstV [1.0], ConstV [2.0]))" = (type_of (DotProd(ConstV [1.0], ConstV [2.0])) = Scalar)
let%test "type_of (DotProd(ConstV [1.0; 2.0], ConstV [2.0; 3.0]))" = (type_of (DotProd(ConstV [1.0; 2.0], ConstV [2.0; 3.0])) = Scalar)
let%test "type_of (DotProd(ConstV [1.0; 2.0; 3.0], ConstV [2.0; 3.0])) raises Wrong" = 
  (try let _ = type_of (DotProd(ConstV [1.0; 2.0; 3.0], ConstV [2.0; 3.0])) in false with Wrong _ -> true | _ -> false)
let%test "type_of (DotProd(ConstV [1.0; 2.0], ConstV [2.0; 3.0; 4.0])) raises Wrong" = 
  (try let _ = type_of (DotProd(ConstV [1.0; 2.0], ConstV [2.0; 3.0; 4.0])) in false with Wrong _ -> true | _ -> false)
let%test "type_of (DotProd(ConstS 5.0, ConstV [1.0; 2.0])) raises Wrong" = 
  (try let _ = type_of (DotProd(ConstS 5.0, ConstV [1.0; 2.0])) in false with Wrong _ -> true | _ -> false)

let%test "type_of (Mag(ConstS 3.0))" = (type_of (Mag(ConstS 3.0)) = Scalar)
let%test "type_of (Mag(ConstV [3.0; 4.0]))" = (type_of (Mag(ConstV [3.0; 4.0])) = Scalar)
let%test "type_of (Mag(T)) raises Wrong" = 
  (try let _ = type_of (Mag(T)) in false with Wrong _ -> true | _ -> false)

let%test "type_of (Angle(ConstV [1.0], ConstV [1.0]))" = (type_of (Angle(ConstV [1.0], ConstV [1.0])) = Scalar)
let%test "type_of (Angle(ConstV [1.0; 2.0], ConstV [1.0; 2.0]))" = (type_of (Angle(ConstV [1.0; 2.0], ConstV [1.0; 2.0])) = Scalar)
let%test "type_of (Angle(ConstV [1.0; 2.0; 3.0], ConstV [1.0; 2.0])) raises Wrong" = 
  (try let _ = type_of (Angle(ConstV [1.0; 2.0; 3.0], ConstV [1.0; 2.0])) in false with Wrong _ -> true | _ -> false)

let%test "type_of (IsZero(ConstS 0.0))" = (type_of(IsZero(ConstS 0.0)) = Bool)
let%test "type_of (IsZero(ConstV [0.0]))" = (type_of(IsZero(ConstV [0.0])) = Bool)
let%test "type_of (IsZero(ConstV [0.0; 0.0]))" = (type_of(IsZero(ConstV [0.0; 0.0])) = Bool)
let%test "type_of (IsZero(ConstV [0.0; 0.0; 0.0]))" = (type_of(IsZero(ConstV [0.0; 0.0; 0.0])) = Bool)
let%test "type_of (IsZero(T))" = (type_of(IsZero(T)) = Bool)

let%test "type_of (Cond(T, ConstS 1.0, ConstS 2.0))" = (type_of (Cond(T, ConstS 1.0, ConstS 2.0)) = Scalar)
let%test "type_of (Cond(F, ConstS 1.0, ConstS 2.0))" = (type_of (Cond(F, ConstS 1.0, ConstS 2.0)) = Scalar)
let%test "type_of (Cond(T, ConstV [1.0], ConstV [2.0]))" = (type_of (Cond(T, ConstV [1.0], ConstV [2.0])) = Vector 1)
let%test "type_of (Cond(F, ConstV [1.0], ConstV [2.0]))" = (type_of (Cond(F, ConstV [1.0], ConstV [2.0])) = Vector 1)
let%test "type_of (Cond(T, ConstS 1.0, ConstV [2.0])) raises Wrong" = 
  (try let _ = type_of (Cond(T, ConstS 1.0, ConstV [2.0])) in false with Wrong _ -> true | _ -> false)
let%test "type_of (Cond(F, ConstV [1.0], ConstS 2.0)) raises Wrong" =
  (try let _ = type_of (Cond(F, ConstV [1.0], ConstS 2.0)) in false with Wrong _ -> true | _ -> false)
let%test "type_of (Cond(ConstS 3.0, ConstS 1.0, ConstS 2.0)) raises Wrong" = 
  (try let _ = type_of (Cond(ConstS 3.0, ConstS 1.0, ConstS 2.0)) in false with Wrong _ -> true | _ -> false)
let%test "eval T" = (eval T = B true)
let%test "eval F" = (eval F = B false)

let%test "eval (Add(T,F))" = (eval (Add(T,F)) = B true)
let%test "eval (Add(ConstS 2.0, ConstS 3.0))" = (eval (Add(ConstS 2.0, ConstS 3.0)) = S 5.0)
let%test "eval (Add(ConstV [1.0], ConstV [2.0]))" = (eval (Add(ConstV [1.0], ConstV [2.0])) = V [3.0])
let%test "eval (Add(ConstS 5.0, F)) raises Wrong" = 
  (try let _ = eval (Add(ConstS 5.0, F)) in false with Wrong _ -> true | _ -> false)
let%test "eval (Add(ConstV [5.0], ConstS 2.0)) raises Wrong" = 
  (try let _ = eval (Add(ConstV [5.0], ConstS 2.0)) in false with Wrong _ -> true | _ -> false)

let%test "eval (Inv(T))" = (eval (Inv(T)) = B false)
let%test "eval (Inv(ConstS 5.0))" = (eval (Inv(ConstS 5.0)) = S (-5.0))
let%test "eval (Inv(ConstV [5.0]))" = (eval (Inv(ConstV [5.0])) = V [-5.0])

let%test "eval (ScalProd(T,F))" = (eval (ScalProd(T,F)) = B false)
let%test "eval (ScalProd(ConstS 2.0, ConstS 3.0))" = (eval (ScalProd(ConstS 2.0, ConstS 3.0)) = S 6.0)
let%test "eval (ScalProd(ConstS 2.0, ConstV [3.0]))" = (eval (ScalProd(ConstS 2.0, ConstV [3.0])) = V [6.0])
let%test "eval (ScalProd(ConstS 5.0, F)) raises Wrong" =
  (try let _ = eval (ScalProd(ConstS 5.0, F)) in false with Wrong _ -> true | _ -> false)
let%test "eval (ScalProd(ConstS 2.0, ConstV [1.0; 2.0; 3.0]))" = (eval (ScalProd(ConstS 2.0, ConstV [1.0; 2.0; 3.0])) = V [2.0; 4.0; 6.0])
let%test "eval (ScalProd(ConstV [1.0; 2.0; 3.0], ConstS 2.0))" = (eval (ScalProd(ConstV [1.0; 2.0; 3.0], ConstS 2.0)) = V [2.0; 4.0; 6.0])
let%test "eval (ScalProd(T, ConstV [1.0; 2.0; 3.0])) raises Wrong" =
  (try let _ = eval (ScalProd(T, ConstV [1.0; 2.0; 3.0])) in false with Wrong _ -> true | _ -> false)

let%test "eval (DotProd(ConstV [1.0], ConstV [2.0]))" = (eval (DotProd(ConstV [1.0], ConstV [2.0])) = S 2.0)
let%test "eval (DotProd(ConstV [1.0; 2.0], ConstV [2.0; 3.0]))" = (eval (DotProd(ConstV [1.0; 2.0], ConstV [2.0; 3.0])) = S 8.0)
let%test "eval (DotProd(ConstV [1.0; 2.0; 3.0], ConstV [2.0; 3.0])) raises Wrong" =
  (try let _ = eval (DotProd(ConstV [1.0; 2.0; 3.0], ConstV [2.0; 3.0])) in false with Wrong _ -> true | _ -> false)
let%test "eval (DotProd(ConstS 5.0, ConstV [1.0; 2.0])) raises Wrong" =
  (try let _ = eval (DotProd(ConstS 5.0, ConstV [1.0; 2.0])) in false with Wrong _ -> true | _ -> false)

let%test "eval (Mag(ConstS 3.0))" = (eval (Mag(ConstS 3.0)) = S 3.0)
let%test "eval (Mag(ConstV [3.0; 4.0]))" = (eval (Mag(ConstV [3.0; 4.0])) = S 5.0)
let%test "eval (Mag(T)) raises Wrong" =
  (try let _ = eval (Mag(T)) in false with Wrong _ -> true | _ -> false)

let%test "eval (Angle(ConstV [1.0], ConstV [0.0])) raises Wrong" = 
  (try let _ = eval (Angle(ConstV [1.0], ConstV [0.0])) in false with Wrong _ -> true | _ -> false)
let%test "eval (Angle(ConstV [1.0; 0.0], ConstV [0.0; 1.0]))" = (eval (Angle(ConstV [1.0; 0.0], ConstV [0.0; 1.0])) = S (Float.pi /. 2.0))
let%test "eval (Angle(ConstV [1.0; 2.0; 3.0], ConstV [1.0; 2.0])) raises Wrong" =
  (try let _ = eval (Angle(ConstV [1.0; 2.0; 3.0], ConstV [1.0; 2.0])) in false with Wrong _ -> true | _ -> false)

let%test "eval (IsZero(ConstS 0.0))" = (eval (IsZero(ConstS 0.0)) = B true)
let%test "eval (IsZero(ConstV [0.0]))" = (eval (IsZero(ConstV [0.0])) = B true)
let%test "eval (IsZero(ConstV [0.0; 0.0]))" = (eval (IsZero(ConstV [0.0; 0.0])) = B true)
let%test "eval (IsZero(T))" = (eval (IsZero(T)) = B false)

let%test "eval (Cond(T, ConstS 1.0, ConstS 2.0))" = (eval (Cond(T, ConstS 1.0, ConstS 2.0)) = S 1.0)
let%test "eval (Cond(F, ConstS 1.0, ConstS 2.0))" = (eval (Cond(F, ConstS 1.0, ConstS 2.0)) = S 2.0)
let%test "eval (Cond(T, ConstV [1.0], ConstV [2.0]))" = (eval (Cond(T, ConstV [1.0], ConstV [2.0])) = V [1.0])
let%test "eval (Cond(F, ConstV [1.0], ConstV [2.0]))" = (eval (Cond(F, ConstV [1.0], ConstV [2.0])) = V [2.0])
let%test "eval (Cond(T, ConstS 1.0, ConstV [2.0])) raises Wrong" =
  (try let _ = eval (Cond(T, ConstS 1.0, ConstV [2.0])) in false with Wrong _ -> true | _ -> false)
let%test "eval (Cond(F, ConstV [1.0], ConstS 2.0)) raises Wrong" =
  (try let _ = eval (Cond(F, ConstV [1.0], ConstS 2.0)) in false with Wrong _ -> true | _ -> false)
let%test "eval (Cond(ConstS 3.0, ConstS 1.0, ConstS 2.0)) raises Wrong" = 
  (try let _ = eval (Cond(ConstS 3.0, ConstS 1.0, ConstS 2.0)) in false with Wrong _ -> true | _ -> false)
