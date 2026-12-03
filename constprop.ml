open Ll
open Datastructures

(* The lattice of symbolic constants ---------------------------------------- *)
module SymConst =
  struct
    type t = NonConst           (* Uid may take on multiple values at runtime *)
           | Const of int64     (* Uid will always evaluate to const i64 or i1 *)
           | UndefConst         (* Uid is not defined at the point *)

    let compare s t =
      match (s, t) with
      | (Const i, Const j) -> Int64.compare i j
      | (NonConst, NonConst) | (UndefConst, UndefConst) -> 0
      | (NonConst, _) | (_, UndefConst) -> 1
      | (UndefConst, _) | (_, NonConst) -> -1

    let to_string : t -> string = function
      | NonConst -> "NonConst"
      | Const i -> Printf.sprintf "Const (%LdL)" i
      | UndefConst -> "UndefConst"

    
  end

(* The analysis computes, at each program point, which UIDs in scope will evaluate 
   to integer constants *)
type fact = SymConst.t UidM.t



(* flow function across Ll instructions ------------------------------------- *)
(* - Uid of a binop or icmp with const arguments is constant-out
   - Uid of a binop or icmp with an UndefConst argument is UndefConst-out
   - Uid of a binop or icmp with an NonConst argument is NonConst-out
   - Uid of stores and void calls are UndefConst-out
   - Uid of all other instructions are NonConst-out
 *)
let insn_flow (u,i:uid * insn) (d:fact) : fact =
  let value_of_operand = function
    | Const i -> SymConst.Const i
    | Id u -> UidM.find_or SymConst.UndefConst d u
    | Null | Gid _ -> SymConst.NonConst
  in
  let result =
    match i with
    | Binop (op, _, lhs, rhs) ->
        (match value_of_operand lhs, value_of_operand rhs with
         | SymConst.Const a, SymConst.Const b ->
             let open Int64 in
             let value =
               match op with
               | Add -> add a b
               | Sub -> sub a b
               | Mul -> mul a b
               | Shl -> shift_left a (to_int b)
               | Lshr -> shift_right_logical a (to_int b)
               | Ashr -> shift_right a (to_int b)
               | And -> logand a b
               | Or -> logor a b
               | Xor -> logxor a b
             in
             SymConst.Const value
         | SymConst.UndefConst, _ | _, SymConst.UndefConst ->
             SymConst.UndefConst
         | _ -> SymConst.NonConst)
    | Icmp (condition, _, lhs, rhs) ->
        (match value_of_operand lhs, value_of_operand rhs with
         | SymConst.Const a, SymConst.Const b ->
             let result =
               match condition with
               | Eq -> a = b
               | Ne -> a <> b
               | Slt -> a < b
               | Sle -> a <= b
               | Sgt -> a > b
               | Sge -> a >= b
             in
             SymConst.Const (if result then 1L else 0L)
         | SymConst.UndefConst, _ | _, SymConst.UndefConst ->
             SymConst.UndefConst
         | _ -> SymConst.NonConst)
    | Store _ -> SymConst.UndefConst
    | Call (Void, _, _) -> SymConst.UndefConst
    | Alloca _ | Load _ | Call _ | Bitcast _ | Gep _ ->
        SymConst.NonConst
  in
  UidM.add u result d

(* The flow function across terminators is trivial: they never change const info *)
let terminator_flow (t:terminator) (d:fact) : fact = d

(* module for instantiating the generic framework --------------------------- *)
module Fact =
  struct
    type t = fact
    let forwards = true

    let insn_flow = insn_flow
    let terminator_flow = terminator_flow
    
    let normalize : fact -> fact = 
      UidM.filter (fun _ v -> v != SymConst.UndefConst)

    let compare (d:fact) (e:fact) : int  = 
      UidM.compare SymConst.compare (normalize d) (normalize e)

    let to_string : fact -> string =
      UidM.to_string (fun _ v -> SymConst.to_string v)

    (* The constprop analysis should take the meet over predecessors to compute the
       flow into a node. You may find the UidM.merge function useful *)
    let combine (ds:fact list) : fact = 
      let meet a b =
        match a, b with
        | SymConst.UndefConst, x | x, SymConst.UndefConst -> x
        | SymConst.NonConst, _ | _, SymConst.NonConst -> SymConst.NonConst
        | SymConst.Const x, SymConst.Const y ->
            if x = y then SymConst.Const x else SymConst.NonConst
      in
      let combine_pair a b =
        UidM.merge
          (fun _ a b ->
             let value =
               meet
                 (Option.value ~default:SymConst.UndefConst a)
                 (Option.value ~default:SymConst.UndefConst b)
             in
             match value with
             | SymConst.UndefConst -> None
             | _ -> Some value)
          a b
      in
      List.fold_left combine_pair UidM.empty ds
  end

(* instantiate the general framework ---------------------------------------- *)
module Graph = Cfg.AsGraph (Fact)
module Solver = Solver.Make (Fact) (Graph)

(* expose a top-level analysis operation ------------------------------------ *)
let analyze (g:Cfg.t) : Graph.t =
  (* the analysis starts with every node set to bottom (the map of every uid 
     in the function to UndefConst *)
  let init l = UidM.empty in

  (* the flow into the entry node should indicate that any parameter to the
     function is not a constant *)
  let cp_in = List.fold_right 
    (fun (u,_) -> UidM.add u SymConst.NonConst)
    g.Cfg.args UidM.empty 
  in
  let fg = Graph.of_cfg init cp_in g in
  Solver.solve fg


(* run constant propagation on a cfg given analysis results ----------------- *)
(* HINT: your cp_block implementation will probably rely on several helper 
   functions.                                                                 *)
let run (cg:Graph.t) (cfg:Cfg.t) : Cfg.t =
  let open SymConst in
  

  let cp_block (l:Ll.lbl) (cfg:Cfg.t) : Cfg.t =
    let b = Cfg.block cfg l in
    let cb = Graph.uid_in cg l in
    let replace_operand fact = function
      | Id u ->
          (match UidM.find_or UndefConst fact u with
           | Const value -> Ll.Const value
           | NonConst | UndefConst -> Ll.Id u)
      | operand -> operand
    in
    let replace_insn u insn =
      let replace = replace_operand (cb u) in
      match insn with
      | Binop (op, ty, lhs, rhs) ->
          Binop (op, ty, replace lhs, replace rhs)
      | Alloca _ -> insn
      | Load (ty, ptr) -> Load (ty, replace ptr)
      | Store (ty, value, ptr) ->
          Store (ty, replace value, replace ptr)
      | Icmp (condition, ty, lhs, rhs) ->
          Icmp (condition, ty, replace lhs, replace rhs)
      | Call (ty, callee, args) ->
          Call (ty, replace callee,
                List.map (fun (arg_ty, arg) -> arg_ty, replace arg) args)
      | Bitcast (ty, value, target_ty) ->
          Bitcast (ty, replace value, target_ty)
      | Gep (ty, base, indices) ->
          Gep (ty, replace base, List.map replace indices)
    in
    let insns = List.map (fun (u, insn) -> u, replace_insn u insn) b.insns in
    let term_uid, term = b.term in
    let replace = replace_operand (cb term_uid) in
    let term =
      match term with
      | Ret (ty, value) -> Ret (ty, Option.map replace value)
      | Br _ -> term
      | Cbr (condition, yes, no) -> Cbr (replace condition, yes, no)
    in
    Cfg.add_block l { insns; term = term_uid, term } cfg
  in

  LblS.fold cp_block (Cfg.nodes cfg) cfg
