open Ast
open Utils

let lookup env x =
  try List.assoc x env
  with Not_found -> raise (DeclareError ("Variable not declared: " ^ x))

let rec optimize e = 
  let rec opt_expr env t =
    match t with
      | Int _ -> t
      | Bool _ -> t
      | Value -> t
    
      | ID id -> 
        (match lookup env id with 
          | Int_Val n -> Int n
          | Bool_Val b -> Bool b
          | Unknown_Val -> ID id)
    
      | Not (e1) ->
        let v1 = opt_expr env e1 in
        (match v1 with
          | Bool b1 -> Bool (not b1)
          | Not e2 -> opt_expr env e2
          | _ -> Not v1)
      
      | Binop (op,e1,e2) ->
        let rec power x n = 
          if n = 0 
            then 1 
          else 
            x * power x (n - 1)
  in
  let rec eval_binop op a b = 
    (match op with 
      | Add -> 
          let rec extract_constants expr =
            (match expr with
              | Int n -> (n, [])
              | Value -> (0, [Value])
              | Binop(Add, left, right) ->
                let (left_const, left_values) = extract_constants left in
                let (right_const, right_values) = extract_constants right in
                (left_const + right_const, left_values @ right_values)
              | _ -> (0, [expr]))
          in
        
          let rec build_value_chain values =
            (match values with
              | [] -> Value 
              | [v] -> v
              | v1::v2::[] -> Binop(Add, v1, v2)
              | v1::rest -> Binop(Add, v1, build_value_chain rest))
          in
        
          let (const_sum, values) = extract_constants (Binop(Add, a, b)) in
          (match const_sum, values with
            | 0, [] -> Int 0
            | n, [] -> Int n
            | 0, vs -> build_value_chain vs
            | n, [] -> Int n 
            | n, vs -> 
              (match vs with
                | [] -> Int n 
                | [v] -> Binop(Add, Int n, v)
                | _ -> Binop(Add, Int n, build_value_chain vs)))
      
      | Sub -> 
        (match a, b with
          | Value, rest -> Binop(Sub, Value, rest)
          | rest, Value -> Binop(Sub, rest, Value)
          | Int n1, Int n2 -> Int (n1 - n2)
          | _ -> Binop(Sub, a, b))

      | Mult -> 
        (match a, b with
          | Int 0, _ | _, Int 0 -> Int 0
          | Int 1, rest | rest, Int 1 -> rest
          | Value, rest -> Binop(Mult, Value, rest)
          | rest, Value -> Binop(Mult, rest, Value)
          | Int n1, Int n2 -> Int (n1 * n2)
          | _ -> Binop(Mult, a, b))

      | Div -> 
        (match a, b with
          | _, Int 0 -> raise DivByZeroError
          | Int 0, _ -> Int 0
          | rest, Int 1 -> rest
          | Value, rest -> Binop(Div, Value, rest)
          | rest, Value -> Binop(Div, rest, Value)
          | Int n1, Int n2 -> Int (n1 / n2)
          | _ -> Binop(Div, a, b))

      | Pow -> 
        (match a, b with
          | Int 0, _ -> Int 0
          | rest, Int 0 | Int 1, rest -> Int 1
          | rest, Int 1 -> rest
          | Value, rest -> Binop(Pow, Value, rest)
          | rest, Value -> Binop(Pow, rest, Value)
          | Int n1, Int n2 -> Int (power n1 n2)
          | _ -> Binop(Pow, a, b))

      | Greater -> 
        (match a, b with
          | Value, rest -> Binop(Greater, Value, rest)
          | rest, Value -> Binop(Greater, rest, Value)
          | Int n1, Int n2 -> Bool (n1 > n2)
          | _ -> Binop(Greater, a, b))

      | Less -> 
        (match a, b with
          | Value, rest -> Binop(Less, Value, rest)
          | rest, Value -> Binop(Less, rest, Value)
          | Int n1, Int n2 -> Bool (n1 < n2)
          | _ -> Binop(Less, a, b))

      | GreaterEqual -> 
        (match a, b with
          | Value, rest -> Binop(GreaterEqual, Value, rest)
          | rest, Value -> Binop(GreaterEqual, rest, Value)
          | Int n1, Int n2 -> Bool (n1 >= n2)
          | _ -> Binop(GreaterEqual, a, b))

      | LessEqual -> 
        (match a, b with
          | Value, rest -> Binop(LessEqual, Value, rest)
          | rest, Value -> Binop(LessEqual, rest, Value)
          | Int n1, Int n2 -> Bool (n1 <= n2)
          | _ -> Binop(LessEqual, a, b))

      | Equal -> 
        (match a, b with
          | Value, rest -> Binop(Equal, Value, rest)
          | rest, Value -> Binop(Equal, rest, Value)
          | Int n1, Int n2 -> Bool (n1 = n2)
          | Bool b1, Bool b2 -> Bool (b1 = b2)
          | _ -> Binop(Equal, a, b))

      | NotEqual -> 
        (match a, b with
          | Value, rest -> Binop(NotEqual, Value, rest)
          | rest, Value -> Binop(NotEqual, rest, Value)
          | Int n1, Int n2 -> Bool (n1 <> n2)
          | Bool b1, Bool b2 -> Bool (b1 <> b2)
          | _ -> Binop(NotEqual, a, b))

      | Or -> 
        (match a, b with
          | Bool true, _ -> Bool (true)
          | Bool false, r -> r
          | l, Bool true -> Bool (true)
          | l, Bool false -> l
          | _ -> Binop(Or, a, b))
        
      | And -> 
        (match a, b with 
          | Bool true, r -> r
          | Bool false, r -> Bool (false)
          | l, Bool true -> l
          | l, Bool false -> Bool (false)
          | _ -> Binop(And, a, b)))
  in 
  let v1 = opt_expr env e1 in 
  let v2 = opt_expr env e2 in
  eval_binop op v1 v2
  in
  let rec opt_stmt env s =
    match s with
      | NoOp -> NoOp
      | Seq (s1,s2) ->
        let v1 = opt_stmt env s1 in
        let env' =
          (match v1 with
            | Assign(s,_,Int n) -> (s,Int_Val n)::env
            | Assign(s,_,Bool b) -> (s,Bool_Val b)::env
            | Assign(s,_,_) -> (s,Unknown_Val)::env
            | _ -> env)
        in
        let v2 = opt_stmt env' s2 in
        Seq(v1,v2)

      | Assign (id,t1,e1) ->
        let v1 = opt_expr env e1 in
        Assign (id,t1,v1)
      
      | If (e1,t1,f1) ->
        let v1 = opt_expr env e1 in
          (match v1 with 
            | Bool true -> opt_stmt env t1
            | Bool false -> opt_stmt env f1
            | _ -> 
              let t2 = opt_stmt env t1 in
              let f2 = opt_stmt env f1 in
              if t2 = f2 then t2 else 
              If (v1,t2,f2))
    
      | While (e1,s1) ->
        let v1 = opt_expr env e1 in 
          (match v1 with
          | Bool false -> NoOp
          | _ -> let s2 = opt_stmt env s1 in 
        While (v1,s2))
    
      | For (id,e1,e2,s1) ->
        let v1 = opt_expr env e1 in 
        let v2 = opt_expr env e2 in
        (match v1,v2 with 
          | Int n1, Int n2 -> 
            if n1 > n2 then 
              Assign(id, Int_Type, Int n1)
            else 
              For(id, v1, v2, opt_stmt env s1)
          | _ -> raise (TypeError "Invalid For Condition"))
    
      | Print (e1) ->
        Print(opt_expr env e1)
  in
  opt_stmt [] e
;;

let rec typecheck e =
  let subtype t1 t2 = 
    (match t1, t2 with
      | Int_Type, Int_Type -> true
      | Bool_Type, Bool_Type -> true
      | Unknown_Type _, _ -> true
      | _, Unknown_Type _ -> true
      | _ -> false)
  in
  let rec type_expr env t =
    (match t with
      | Int _ -> Int_Type
      | Bool _ -> Bool_Type
      | Value -> Unknown_Type(fresh())
      | ID id -> lookup env id
  
      | Not e1 ->
        let v1 = type_expr env e1 in
        if subtype v1 Bool_Type then Bool_Type
        else raise (TypeError "TypeError")

      | Binop (op, e1, e2) ->
        let v1 = type_expr env e1 in
        let v2 = type_expr env e2 in
        (match op with 
          | Add | Sub | Mult | Div | Pow ->
            if subtype v1 Int_Type && subtype v2 Int_Type then Int_Type 
            else raise (TypeError "TypeError")
          | And | Or ->
            if subtype v1 Bool_Type && subtype v2 Bool_Type then Bool_Type 
            else raise (TypeError "TypeError")
          | Greater | Less | GreaterEqual | LessEqual | Equal | NotEqual ->
            if subtype v1 v2 && subtype v2 v1 then Bool_Type 
            else raise (TypeError "TypeError")))
  in
  let union_env env1 env2 =
    List.fold_left (fun acc (x,t) ->
      (match List.assoc_opt x env2 with
      | Some t1 when t = t1 -> (x,t)::acc
      | _ -> acc)
    ) [] env1
  in
  let rec type_stmt env s =
    (match s with
      | NoOp -> env
      | Seq (s1, s2) ->
        let env1 = type_stmt env s1 in 
        type_stmt env1 s2

      | Assign (id,t1,e1) ->
        let v1 = type_expr env e1 in
        if not (subtype v1 t1) then 
          raise (TypeError "TypeError: Assign")
        else 
          (id,t1)::List.remove_assoc id env
      
      | Print(s1) ->
        let _ = type_expr env s1 in
        env
      
      | If(e1,s1,s2) ->
        let v1 = type_expr env e1 in
        if not (subtype v1 Bool_Type) then 
          raise (TypeError "TypeError: If")
        else
          let env1 = type_stmt env s1 in
          let env2 = type_stmt env s2 in
          union_env env1 env2

      | While(e1, s1) ->
        let v1 = type_expr env e1 in
        if not (subtype v1 Bool_Type) then 
          raise (TypeError "TypeError: While")
        else 
          type_stmt env s1

      | For(id, e1, e2, s1) ->
        let v1 = type_expr env e1 in
        let v2 = type_expr env e2 in
        if not (subtype v1 Int_Type && subtype v2 Int_Type) then 
          raise (TypeError "TypeError: For")
        else 
          let env1 = (id, Int_Type)::env in
          type_stmt env1 s1)
  in  
  let _ = type_stmt [] e in
  true
;;

let rec infer e = 
  let rec update_env env id typeval =
    (match env with
    | [] -> [(id, typeval)]
    | (x, t1)::rest ->
        if x = id then (x, typeval)::rest
        else (x, t1)::(update_env rest id typeval))
  in
  let rec update_expr env t =
    (match t with 
      | Int _ | Bool _ | Value -> t
      | ID id -> ID id
      | Not e -> Not (update_expr env e)
      | Binop (op,e1,e2) -> Binop (op,update_expr env e1,update_expr env e2))
  in
  let rec replace_type env t1 t2 = 
    (match env with 
    | [] -> []
    | (id,type1)::rest -> 
      let type2 = (if type1 = t1 then t2 else type1) 
      in (id,type2)::(replace_type rest t1 t2))
  in
  let is_unknown t = 
    match t with 
      | Unknown_Type _ -> true
      | _ -> false
  in  
  let compatible t1 t2 = 
    (match t1,t2 with
      | Int_Type, Int_Type | Bool_Type, Bool_Type -> true
      | Unknown_Type _, Unknown_Type _ -> true
      | Int_Type, Unknown_Type _ | Unknown_Type _, Int_Type -> true
      | Bool_Type, Unknown_Type _ | Unknown_Type _, Bool_Type -> true
      | _, _ -> false)
  in 
  let find_binding t1 typeval =
    (let matches (a,b) =
      match a,b with
      | Unknown_Type t, _ -> if t = t1 then true else false
      | _, Unknown_Type t -> if t = t1 then true else false
      | _ -> false
    in
    match List.find_opt matches typeval with
      | Some (Unknown_Type t, v2) -> if t = t1 then Some v2 else None
      | Some (v1, Unknown_Type t) -> if t = t1 then Some v1 else None 
      | _ -> None)  
  in
  let rec unify t1 t2 typeval = 
    match t1,t2 with 
      | Unknown_Type n, t -> 
        (match find_binding n typeval with
          | Some value -> 
              if value = t || is_unknown value then typeval
              else 
                if compatible value t then
                  (Unknown_Type n, t)::typeval
                else raise (TypeError ("Unification Error"))
          | None -> (Unknown_Type n, t)::typeval)
      | t, Unknown_Type n -> unify (Unknown_Type n) t typeval
      | _, _ -> 
        if compatible t1 t2 then typeval
        else raise (TypeError ("Unification Error"))
  in
  let rec resolver env typeval = 
  match typeval with
    | [] -> env
    | (t1,t2)::rest ->
      match t1,t2 with 
        | Unknown_Type n1, Int_Type -> 
          let updated_env = replace_type env t1 Int_Type in
          let updated_rest = List.map (fun (a,b) -> 
            (if a = t1 then Int_Type else a,
             if b = t1 then Int_Type else b)) rest
          in
          resolver updated_env updated_rest
        | Int_Type, Unknown_Type n2 -> 
          let updated_env = replace_type env t2 Int_Type in
          let updated_rest = List.map (fun (a,b) -> 
            (if a = t2 then Int_Type else a,
             if b = t2 then Int_Type else b)) rest
          in
          resolver updated_env updated_rest
        | Unknown_Type n1, Bool_Type -> 
          let updated_env = replace_type env t1 Bool_Type in
          let updated_rest = List.map (fun (a,b) -> 
            (if a = t1 then Bool_Type else a,
             if b = t1 then Bool_Type else b)) rest
          in
          resolver updated_env updated_rest
        | Bool_Type, Unknown_Type n2 -> 
          let updated_env = replace_type env t2 Bool_Type in
          let updated_rest = List.map (fun (a,b) -> 
            (if a = t2 then Bool_Type else a,
             if b = t2 then Bool_Type else b)) rest
          in
          resolver updated_env updated_rest
        | Unknown_Type n1, Unknown_Type n2 -> 
          let updated_env = replace_type (replace_type env t1 Int_Type) t2 Int_Type in
          let updated_rest = List.map (fun (a,b) -> 
            (if a = t1 || a = t2 then Int_Type else a,
             if b = t1 || b = t2 then Int_Type else b)) rest
          in
          resolver updated_env updated_rest
        | _, _ -> resolver env rest
in
  let rec infer_expr env t typeval =
    (match t with
      | Int _ -> (Int_Type, typeval)
      | Bool _ -> (Bool_Type, typeval)
      | Value -> (Unknown_Type(fresh()), typeval)
      | ID id -> (lookup env id, typeval)

      | Not e1 ->
        let (t,v) = infer_expr env e1 typeval in
        (Bool_Type, unify t Bool_Type v)

      | Binop (op, e1, e2) ->
        let (t1,v1) = infer_expr env e1 typeval in 
        let (t2,v2) = infer_expr env e2 v1 in 
        (match op with 
          | Add | Sub | Mult | Div | Pow ->
            let v3 = unify t1 Int_Type v2 in
            let v4 = unify t2 Int_Type v3 in
            (Int_Type, v4)

          | Greater | Less | GreaterEqual | LessEqual -> 
            let v3 = unify t1 Int_Type v2 in
            let v4 = unify t2 Int_Type v3 in
            (Bool_Type, v4)
    
          | Equal | NotEqual ->
            let v3 = unify t1 t2 v2 in
            (Bool_Type, v3)

          | And | Or -> 
            let v3 = unify t1 Bool_Type v2 in
            let v4 = unify t2 Bool_Type v3 in
            (Bool_Type, v4)))
  in
  let rec infer_stmt env t typeval =
    (match t with 
      | NoOp -> (env, NoOp, typeval)

      | Seq (s1,s2) ->
        let (env1, t1, v1) = infer_stmt env s1 typeval in
        let (env2, t2, v2) = infer_stmt env1 s2 v1 in
        (env2, Seq (t1, t2), v2)

      | Assign (id,t1,e1) ->
        let (t2,v1) = infer_expr env e1 typeval in
        let v2 = unify t1 t2 v1 in
        let env1 = 
          if List.mem_assoc id env
            then update_env env id t2
          else (id, t2)::env
        in
        (env1, Assign (id, t2, update_expr env1 e1), v2)
  
      | If(e1,s1,s2) ->
        let (t1,v1) = infer_expr env e1 typeval in
        let v2 = unify t1 Bool_Type v1 in
        let (env1,u1,v3) = infer_stmt env s1 v2 in
        let (env2,u2,v4) = infer_stmt env s2 v3 in
        let env3 = 
          List.fold_left 
          (fun acc (id, t2) -> 
             if List.mem_assoc id acc then 
               let t3 = lookup acc id in
               if t2 = t3 || is_unknown t2 || is_unknown t3
               then update_env acc id t2
               else raise (TypeError ("If Error"))
             else (id,t2)::acc)
          env1 env2
        in 
        (env3, If (update_expr env3 e1, u1, u2), v4)
      
      | For(id,e1,e2,s1) ->
        let (t1, v1) = infer_expr env e1 typeval in
        let (t2, v2) = infer_expr env e2 v1 in
        let v3 = unify t1 Int_Type v2 in
        let v4 = unify t2 Int_Type v3 in
        let env1 = 
          if List.mem_assoc id env
            then update_env env id Int_Type
          else (id, Int_Type)::env
        in
        let (s2, s3, v5) = infer_stmt env1 s1 v4 in
        (s2, For (id, update_expr s2 e1, update_expr s2 e2, s3), v5)

      | While (e1, s1) ->
          let (t1, v1) = infer_expr env e1 typeval in
          let v2 = unify t1 Bool_Type v1 in
          let (s2, s3, v3) = infer_stmt env s1 v2 in
          (s2, While (update_expr s2 e1, s3), v3)
          
      | Print e1 ->
          let (t1, v1) = infer_expr env e1 typeval in
          (env, Print (update_expr env e1), v1))
  in
  let (env, stmt, typeval) = infer_stmt [] e [] in
  let resolved_env = resolver env typeval in
  let rec apply_typeval t =
    (match t with
    | NoOp -> NoOp
    | Seq (s1,s2) -> Seq (apply_typeval s1, apply_typeval s2)
    | Assign (id,t1,e1) ->
        let t2 = 
          try lookup resolved_env id
          with DeclareError _ -> t1 
        in
        Assign (id, t2, update_expr resolved_env e1)
    | If (e1,s1,s2) -> If (update_expr resolved_env e1, apply_typeval s1, apply_typeval s2)
    | For (id,e1,e2,s1) ->
        For (id, update_expr resolved_env e1, update_expr resolved_env e2, apply_typeval s1)
    | While (e1,s1) -> While (update_expr resolved_env e1, apply_typeval s1)
    | Print e1 -> Print (update_expr resolved_env e1))
  in
  apply_typeval stmt
;;