open Syntax
open Term

let hello_rules (rules:rule list) : unit =
  Format.printf
    "Hello! I have received a list of %d rules; the first one is:\n%a\n"
    (List.length rules)
    Rule.pp (List.hd rules);

  (* Exemple d'utilisation de Subst.map *)

  (* Création des variables et fonctions utilisées pour l'exemple *)
  let vx = Var.mk_var "X" in
  let vy = Var.mk_var "Y" in
  let vz = Var.mk_var "Z" in
  let x = Var vx in
  let f = mk_fsym "f" in
  let g = mk_fsym "g" in
  let a = Fun (mk_fsym "a", []) in

  (* Une substitution sigma = {x -> f(a)} *)
  let sigma = Subst.update Subst.empty vx (Fun (f, [a])) in

  (* Une substitution theta = {y -> g(x,x), z -> f(x)} *)
  let theta =
    Subst.update
      (Subst.update Subst.empty vy (Fun (g, [x; x])))
      vz (Fun (f, [x]))

  in

  (* Afficher sigma, theta *)
  Format.printf "\nExample:\n";
  Format.printf "sigma = %a\n" (Subst.pp Term.pp) sigma;
  Format.printf "theta = %a\n" (Subst.pp Term.pp) theta;
 
  (* theta' = theta où on a appliqué sigma pour remplacer x par f(a) partout *)
  let theta' = Subst.map (Term.apply sigma) theta in
  Format.printf "theta' = %a\n" (Subst.pp Term.pp) theta'
    


let hello_query (q:atom) : unit =
  Format.printf
    "Hello! I have received a query: %a.\n"
    Atom.pp q

(* 1. UNIFICATION ET SÉLECTION   
(*verification des repetitions de de la meme variable dans une terme*)                                             *)
let rec verif_rep (v : var) (t : term) : bool =
  match t with
  | Var x -> x = v
  | Fun (_, args) -> List.exists (verif_rep v) args

(* une 2 list en mettant un element apres l'autre de chaque listes*)
let rec unionT (l : term list) (k : term list) : (term * term) list =
  match (l, k) with
  | [], [] -> []
  | x :: r1, y :: r2 -> (x, y) :: unionT r1 r2
  | _ -> failwith "unionT: tailles de listes différentes" (*recommandation de Dune *)

let rec subterm (t0 : (term * term) list) (sub : subst) : (term * term) list =
  match t0 with
  | [] -> []
  | (t1, t2) :: r -> (Term.apply sub t1, Term.apply sub t2) :: subterm r sub

let rec unif (tl : (term * term) list) (theta : subst) : subst option =
  match tl with
  | [] -> Some theta
  | (s, t) :: r ->
      if s = t then unif r theta
      else
        match (s, t) with
        | Fun (f1, l), Fun (f2, k) ->
            if f1 = f2 && List.length l = List.length k then
              unif (unionT l k @ r) theta
            else None
        | Var x, t | t, Var x ->
            if verif_rep x t then None
            else
              let sub = Subst.update Subst.empty x t in
              let r1 = subterm r sub in
              let theta1 = Subst.map (Term.apply sub) theta in
              let theta2 = Subst.update theta1 x t in
              unif r1 theta2

(* Selection *)
let select (r : rule) : atom =
  let rec find_fun = function
    | [] -> None
    | a :: rest ->
        match a.Atom.arg with
        | Term.Fun _ -> Some a
        | Term.Var _ -> find_fun rest
  in
  match find_fun r.Rule.hyps with
  | Some a -> a
  | None -> r.Rule.concl

let rec retire (a : 'a) (l : 'a list) : 'a list =
  match l with
  | [] -> []
  | x :: r -> if a = x then retire a r else x :: retire a r

let freshen_rule (r : rule) : rule =
  let var_map = ref [] in
  let fresh_var (v : var) : term =
    match List.assoc_opt v !var_map with
    | Some fresh_v -> Var fresh_v
    | None ->
        let fresh_v = Var.refresh v in
        var_map := (v, fresh_v) :: !var_map;
        Var fresh_v
  in
  Rule.map fresh_var r

(* Resolution : On a fait en sorte de ne jamais faire une resolution avec un atome dont l'argument est une variable *)
let resol (r1 : rule) (r2 : rule) : rule option =
  let r2 = freshen_rule r2 in
  let b1 = select r1 in
  let b2 = select r2 in
  
  match (b1.Atom.arg, b2.Atom.arg) with
  | Term.Var _, _ | _, Term.Var _ -> None
  | _ ->
      match (b1 = r1.concl, b2 = r2.concl) with
      | true, false -> (
          match unif [ (b2.Atom.arg, r1.concl.Atom.arg) ] Subst.empty with
          | None -> None
          | Some sub ->
              let new_r = { Rule.hyps = retire b2 r2.hyps @ r1.hyps; concl = r2.concl } in
              Some (Rule.apply sub new_r))
      | false, true -> (
          match unif [ (b1.Atom.arg, r2.concl.Atom.arg) ] Subst.empty with
          | None -> None
          | Some sub ->
              let new_r = { Rule.hyps = retire b1 r1.hyps @ r2.hyps; concl = r1.concl } in
              Some (Rule.apply sub new_r))
      | _ -> None

(* 2. NORMALISATION ET NETTOYAGE *)
(* Récupère l'ensemble des variables d'un terme *)
let rec vars_of_term (t : term) : var list =
  match t with
  | Var x -> [x]
  | Fun (_, args) -> List.concat_map vars_of_term args

(* Supprime les doublons de liste *)
let suppD l =
  let rec aux acc = function
    | [] -> List.rev acc
    | x :: xs -> if List.mem x xs then aux acc xs else aux (x :: acc) xs
  in
  aux [] l

(* Simplification : 
   Supprime les hypothèses en double dans la même règle.
   Supprime les hypothèses att(X) où X est une variable n'apparaissant pas dans la conclusion. *)
let clean_hyps (r : rule) : rule =
  let concl_vars = vars_of_term r.Rule.concl.Atom.arg in
  let rec filter_hyps = function
    | [] -> []
    | a :: rest ->
        match a.Atom.arg with
        | Var x when not (List.mem x concl_vars) ->
            (* Variable morte x absente de la conclusion : hypothèse triviale supprimée ! *)
            filter_hyps rest
        | _ -> a :: filter_hyps rest
  in
  let clean_hyps = suppD (filter_hyps r.Rule.hyps) in
  { r with Rule.hyps = clean_hyps }

(* Élimine les règles triviales ( A => A) *)
let is_valid_rule (r : rule) : bool =
  not (List.mem r.Rule.concl r.Rule.hyps)

(* Permet de reconnaitre 2 regles identique mais dont le nom de variable varie. ce qui va empecher les boucles infinie*)
let normalise_r (r : rule) : rule =
  let var_map = ref [] in
  let counter = ref 0 in
  let rec norm_term = function
    | Var v ->
        let id =
          match List.assoc_opt v !var_map with
          | Some id -> id
          | None ->
              let id = !counter in
              incr counter;
              var_map := (v, id) :: !var_map;
              id
        in
        Var (Var.mk_var ("x" ^ string_of_int id))
    | Fun (f, args) -> Fun (f, List.map norm_term args)
  in
  let norm_atom (a : atom) : atom = { a with Atom.arg = norm_term a.arg } in
  { Rule.hyps = List.map norm_atom r.Rule.hyps; concl = norm_atom r.concl }

let mem_rule (r : rule) (l : rule list) : bool =
  let nr = normalise_r r in
  List.exists (fun x -> x = nr) l

(* saturation *)

(* Limite la taille des règles pour éviter l'explosion combinatoire *)
(* les fonction term_deph et rule_depth ont ete fait entierment par l'IA 
car on bloquais sur l'explosion des combinaisons qui faisait planter le progamme sur nos testes *)
let rec term_depth = function
  | Var _ -> 1
  | Fun (_, args) -> 1 + List.fold_left (fun acc t -> max acc (term_depth t)) 0 args

let rule_depth (r : rule) : int =
  let max_hyp = List.fold_left (fun acc a -> max acc (term_depth a.Atom.arg)) 0 r.Rule.hyps in
  max max_hyp (term_depth r.Rule.concl.Atom.arg)

  (* resout une regle avec les regles d'une listes *)
let rec resol_l1 (r1 : rule) (r2s : rule list) (acc : rule list) : rule list =
  match r2s with
  | [] -> acc
  | r2 :: rest ->
      let acc =
        match resol r1 r2 with
        | Some nr when rule_depth nr <= 8 && not (mem_rule nr acc) -> nr :: acc
        | _ -> acc
      in
      let acc =
        match resol r2 r1 with
        | Some nr when rule_depth nr <= 8 && not (mem_rule nr acc) -> nr :: acc
        | _ -> acc
      in
      resol_l1 r1 rest acc

 (* utilise resol_l1 sur chaque element de new (la nouvelle liste) pour  *)
let rec resol_l2 (news : rule list) (r0 : rule list) (acc : rule list) : rule list =
  match news with
  | [] -> acc
  | r1 :: r ->
      let acc = resol_l1 r1 r0 acc in
      resol_l2 r r0 acc

let rec satur_step (all_rules : rule list) (new_rules : rule list) : rule list =
  let generated = resol_l2 new_rules all_rules [] in
  let clean = List.map clean_hyps generated in
  let valid = List.filter is_valid_rule clean in
  let norm_generated = List.map normalise_r valid in
  let vrai_new = List.filter (fun r -> not (mem_rule r all_rules)) norm_generated in
  match vrai_new with
  | [] -> all_rules
  | l  -> satur_step (all_rules @ l) l

let satur (r0 : rule list) : rule list =
  let norm_r0 = List.map normalise_r r0 in
  satur_step norm_r0 norm_r0


(* CHECK SECRET *)
let filter_sol (r0 : rule list) : rule list =
  List.filter (fun r -> select r = r.concl) r0

let rule_v (target_p : Atom.psym) (m : term) (r : rule) : bool =
  match r with
  | { Rule.hyps = []; concl = { Atom.p = p; arg = a } } -> p = target_p && a = m
  | _ -> false

let check_i (c_sol : rule list) (m : term) : bool =
  let att_e = Atom.mk_psym "att*" in
  let att_o = Atom.mk_psym "att" in
  let query_r : rule = {
    Rule.hyps = [ { Atom.p = att_o; arg = m } ];
    Rule.concl = { Atom.p = att_e; arg = m };
  } in
  let ce_all = satur (query_r :: c_sol) in
  let ce_sol = filter_sol ce_all in
  let vue = List.exists (rule_v att_e m) ce_sol in
  not vue