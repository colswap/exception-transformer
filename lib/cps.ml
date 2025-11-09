(*
 * SNU 4190.310 Programming Languages
 * Homework "Continuation Passing Style" Skeleton
 *)

open Xexp

let count = ref 0

let new_name () =
  let _ = count := !count + 1 in
  "x_" ^ string_of_int !count

let rec alpha_conv exp subst =
  match exp with
  | Num n -> Num n
  | Var x -> ( try Var (List.assoc x subst) with Not_found -> Var x)
  | Fn (x, e) ->
      let x' = new_name () in
      let subst' = (x, x') :: subst in
      Fn (x', alpha_conv e subst')
  | Fnr (f, x, e) ->
      let x' = new_name () in
      let f' = new_name () in
      let subst' = (f, f') :: (x, x') :: subst in
      Fnr (f', x', alpha_conv e subst')
  | App (e1, e2) -> App (alpha_conv e1 subst, alpha_conv e2 subst)
  | Ifp (e1, e2, e3) ->
      Ifp (alpha_conv e1 subst, alpha_conv e2 subst, alpha_conv e3 subst)
  | Add (e1, e2) -> Add (alpha_conv e1 subst, alpha_conv e2 subst)
  | Pair (e1, e2) -> Pair (alpha_conv e1 subst, alpha_conv e2 subst)
  | Fst e -> Fst (alpha_conv e subst)
  | Snd e -> Snd (alpha_conv e subst)
  | Raise e -> Raise (alpha_conv e subst)
  | Handle (e1, x, e2) ->
      let x' = new_name () in
      let subst' = (x, x') :: subst in (* x를 x'로 치환할 준비 *)
      Handle (alpha_conv e1 subst, x', alpha_conv e2 subst') (* e2 내부의 x도 x'로 치환됨 *)

(* TODO : Complete this function *)
let rec xcps' exp =
  let k_h = new_name () in (* k_h는 (정상 컨티뉴에이션, 예외 컨티뉴에이션) 쌍을 바인딩할 이름 *)
  match exp with
  (* Constant expressions *)
  | Num n -> Fn (k_h, App (Fst (Var k_h), Num n))
  | Var x -> Fn (k_h, App (Fst (Var k_h), Var x))
  | Fn (x, e_body) -> Fn (k_h, App (Fst (Var k_h), Fn (x, xcps' e_body)))
  | Fnr (f, x, e_body) -> Fn (k_h, App (Fst (Var k_h), Fnr (f, x, xcps' e_body))) (* 스켈레톤의 오타 수정됨 *)
  
  (* Non constant expressions *)
  | App (e1, e2) ->
      let f_val = new_name () in
      let arg_val = new_name () in
      Fn (k_h,
          App (xcps' e1,
               Pair (
                 Fn (f_val, (* e1 정상, f_val 얻음 *)
                     App (xcps' e2,
                          Pair (
                            Fn (arg_val, (* e2 정상, arg_val 얻음 *)
                                App (App (Var f_val, Var arg_val), Var k_h) (* 함수 적용, 현재 k_h 쌍 전달 *)
                            ),
                            Snd (Var k_h) (* e2 예외시 전파 *)
                          )
                     )
                 ),
                 Snd (Var k_h) (* e1 예외시 전파 *)
               )
          )
      )
  | Ifp (e_cond, e_then, e_else) ->
      let v_cond = new_name () in
      Fn (k_h,
          App (xcps' e_cond,
               Pair (
                 Fn (v_cond, (* 조건식 정상, v_cond 얻음 *)
                     Ifp (Var v_cond,
                          App (xcps' e_then, Var k_h), (* 참 분기, 현재 k_h 쌍 사용 *)
                          App (xcps' e_else, Var k_h)  (* 거짓 분기, 현재 k_h 쌍 사용 *)
                     )
                 ),
                 Snd (Var k_h) (* 조건식 예외시 전파 *)
               )
          )
      )
  | Add (e1, e2) -> (* 스켈레톤에서 제공된 것과 동일한 구조 *)
      let v1 = new_name () in
      let v2 = new_name () in
      Fn (k_h,
          App (xcps' e1,
               Pair (
                 Fn (v1,
                     App (xcps' e2,
                          Pair (
                            Fn (v2, App (Fst (Var k_h), Add (Var v1, Var v2))),
                            Snd (Var k_h) 
                          )
                     )
                 ),
                 Snd (Var k_h)
               )
          )
      )
  | Pair (e1, e2) ->
      let v1 = new_name () in
      let v2 = new_name () in
      Fn (k_h,
          App (xcps' e1,
               Pair (
                 Fn (v1,
                     App (xcps' e2,
                          Pair (
                            Fn (v2, App (Fst (Var k_h), Pair (Var v1, Var v2))),
                            Snd (Var k_h) (* e2 예외시 전파 *)
                          )
                     )
                 ),
                 Snd (Var k_h) (* e1 예외시 전파 *)
               )
          )
      )
  | Fst e_p ->
      let v_p = new_name () in
      Fn (k_h,
          App (xcps' e_p,
               Pair (
                 Fn (v_p, App (Fst (Var k_h), Fst (Var v_p))),
                 Snd (Var k_h) (* e_p 예외시 전파 *)
               )
          )
      )
  | Snd e_p ->
      let v_p = new_name () in
      Fn (k_h,
          App (xcps' e_p,
               Pair (
                 Fn (v_p, App (Fst (Var k_h), Snd (Var v_p))),
                 Snd (Var k_h) (* e_p 예외시 전파 *)
               )
          )
      )
  | Raise e_val_expr ->
      let v_exn = new_name () in
      Fn (k_h,
          App (xcps' e_val_expr, (* 발생시킬 예외 값을 평가 *)
               Pair (
                 Fn (v_exn, (* 정상적으로 v_exn 값 얻음 *)
                     App (Snd (Var k_h), Var v_exn) (* 현재 예외 컨티뉴에이션(k_h.2) 호출 *)
                 ),
                 Snd (Var k_h) (* e_val_expr 평가 중 예외 발생 시, 해당 예외를 그대로 전파 *)
               )
          )
      )
  | Handle (e1, x, e2) -> 
      (* x는 alpha_conv 단계에서 이미 고유한 이름으로 처리되었고, e2 내부의 x도 해당 고유한 이름으로 치환된 상태임 *)
      Fn (k_h,
          App (xcps' e1, (* e1을 새로운 컨티뉴에이션 쌍으로 평가 *)
               Pair (
                 Fst (Var k_h), (* e1 정상 실행 시: Handle 표현식 전체의 정상 컨티뉴에이션(k_h.1) 사용 *)
                 Fn (x, (* e1 예외 발생 시: 이 함수가 호출됨. x는 발생한 예외 값을 바인딩함. *)
                     App (xcps' e2, Var k_h) (* 핸들러 e2를 Handle 표현식 전체의 원래 컨티뉴에이션 쌍(k_h)으로 평가 *)
                 )
               )
          )
      )

let xcps exp = xcps' (alpha_conv exp [])