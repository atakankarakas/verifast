open Vf_mir_decoder
open Refinement_checker

let memoize f =
  let cache = Hashtbl.create 100 in
  fun x ->
    match Hashtbl.find_opt cache x with
    | Some y -> y
    | None ->
        let y = f x in
        Hashtbl.add cache x y;
        y

(** Ignore `/*@~mut@*/` directives *)
let ignore_directives = ref false
let push xs_ref x = xs_ref := x :: !xs_ref
let rustc_args = ref []

let original_path, verified_path =
  let rec process_args = function
    | flag :: args when String.starts_with ~prefix:"--" flag -> (
        match flag :: args with
        | "--" :: [ original_path; verified_path ] ->
            (original_path, verified_path)
        | "--ignore-directives" :: args ->
          ignore_directives := true;
          process_args args
        | "--verbose" :: value :: args ->
            verbosity :=
              begin match int_of_string_opt value with
                None -> failwith "--verbose expects an integer argument"
              | Some n -> n
              end;
            process_args args
        | "--rustc-args" :: value :: args ->
            rustc_args := !rustc_args @ String.split_on_char ' ' value;
            process_args args
        | _ -> failwith ("No such flag: " ^ flag))
    | [ original_path; verified_path ] -> (original_path, verified_path)
    | _ ->
        print_endline
          "Usage: refinement_checker [--ignore-directives] [--verbose N] [--rustc-args ARGS] [--] <original_path> \
           <verified_path>\n\n\
           Checks that each behavior of each function in the original path is \
           also exhibited by the corresponding function in the verified path\n\n
           Options:\n\
               --ignore-directives     Ignore /*@~mut@*/ directives";
        exit 1
  in
  process_args (List.tl (Array.to_list Sys.argv))

let () =
  if !ignore_directives then
    push rustc_args "--vf-rust-mir-exporter:no-preprocess"
  else
    push rustc_args "--vf-rust-mir-exporter:preprocess-readonly"

let () = Perf.init_windows_error_mode ()

let original_vf_mir =
  decode_vf_mir @@ VfMirRd.VfMir.of_message @@ Frontend.get_vf_mir !rustc_args original_path

let verified_vf_mir =
  decode_vf_mir @@ VfMirRd.VfMir.of_message @@ Frontend.get_vf_mir !rustc_args verified_path

let ensure_unique_keys kvs =
  let keys_seen = Hashtbl.create (List.length kvs) in
  kvs |> List.map @@ fun (k, v) ->
    let seen = Hashtbl.find_all keys_seen k in
    Hashtbl.add keys_seen k ();
    if seen = [] then (k, v) else (Printf.sprintf "%s__%d" k (List.length seen), v)

(* Check, for each function body in original_vf_mir, that there is a matching function body in verified_vf_mir *)
let original_bodies =
  original_vf_mir.bodies
  |> List.map (fun body -> (canonicalize_def_path body.def_path, body))
  |> ensure_unique_keys

let verified_bodies =
  verified_vf_mir.bodies
  |> List.map (fun body -> (canonicalize_def_path body.def_path, body))
  |> ensure_unique_keys

let get_line_offsets text =
  let rec get_line_offsets' text offset acc =
    match String.index_from_opt text offset '\n' with
    | None -> List.rev acc
    | Some i -> get_line_offsets' text (i + 1) ((i + 1) :: acc)
  in
  get_line_offsets' text 0 [ 0 ]

let load_file_core path =
  let chan = open_in path in
  let contents = Frontend.input_fully chan in
  close_in chan;
  let line_offsets = Array.of_list (get_line_offsets contents) in
  (contents, line_offsets)

let load_file = memoize load_file_core
let decode_body_span (body: body) = decode_span body.span

let load_span_snippet span =
  let (path, start_line, start_col), (_, end_line, end_col) = span in
  let contents, line_offsets = load_file path in
  let start_offset = line_offsets.(start_line - 1) + start_col in
  let end_offset = line_offsets.(end_line - 1) + end_col in
  String.sub contents start_offset (end_offset - start_offset)

let closure_parent_def_path def_path =
  (* Find the final : in the def_path *)
  let last_colon = String.rindex def_path ':' in
  assert (String.sub def_path (last_colon - 1) 11 = "::{closure#");
  String.sub def_path 0 (last_colon - 1)

let rec bodies_are_identical def_path body0 body1 =
  body0.def_kind = body1.def_kind &&
  if body0.def_kind = Closure then
    load_span_snippet (decode_body_span body0) = load_span_snippet (decode_body_span body1) &&
    let parent_def_path = closure_parent_def_path def_path in
    match List.assoc_opt parent_def_path original_bodies, List.assoc_opt parent_def_path verified_bodies with
    | Some parent_body0, Some parent_body1 ->
      bodies_are_identical parent_def_path parent_body0 parent_body1
    | _ -> false
  else
    not body0.is_from_expansion && not body1.is_from_expansion &&
    let snippet0 = load_span_snippet (decode_body_span body0) in
    let snippet1 = load_span_snippet (decode_body_span body1) in
    snippet0 = snippet1

let wrapper_fn_spans =
  verified_bodies |> List.map (fun (fn, body) ->
    if String.ends_with ~suffix:"__VeriFast_wrapper" fn then
      [decode_body_span body]
    else []) |> List.flatten

let original_checked_spans = ref []
let verified_checked_spans = ref wrapper_fn_spans

let check_body_refines_body def_path body verified_body =
  if bodies_are_identical def_path body verified_body then begin
    if !verbosity >= verbosity_body then
      Printf.printf "Function bodies for %s are identical\n" def_path
  end else (
    if !verbosity >= verbosity_body then
      Printf.printf
        "Function bodies for %s are different; checking refinement...\n" def_path;
    check_body_refines_body original_bodies verified_bodies def_path body verified_body;
    push original_checked_spans (decode_body_span body);
    push verified_checked_spans (decode_body_span verified_body))

let skip_whitespace contents offset =
  let rec skip_whitespace' offset =
    if offset = String.length contents then offset
    else
      match contents.[offset] with
      | ' ' | '\t' | '\n' | '\r' -> skip_whitespace' (offset + 1)
      | '/' ->
          if offset + 1 < String.length contents then
            match contents.[offset + 1] with
            | '/' ->
                let rec skip_comment offset =
                  if offset = String.length contents then offset
                  else
                    match contents.[offset] with
                    | '\n' -> skip_whitespace' (offset + 1)
                    | _ -> skip_comment (offset + 1)
                in
                skip_comment (offset + 2)
            | '*' ->
                let rec skip_comment offset nesting_depth =
                  if offset = String.length contents then
                    failwith "Unexpected EOF in comment"
                  else
                    match contents.[offset] with
                    | '*' ->
                        if offset + 1 < String.length contents then
                          match contents.[offset + 1] with
                          | '/' ->
                              if nesting_depth = 1 then
                                skip_whitespace' (offset + 2)
                              else skip_comment (offset + 2) (nesting_depth - 1)
                          | _ -> skip_comment (offset + 1) nesting_depth
                        else failwith "Unexpected EOF in comment"
                    | '/' ->
                        (* Handle nested comments *)
                        if offset + 1 < String.length contents then
                          match contents.[offset + 1] with
                          | '*' -> skip_comment (offset + 2) (nesting_depth + 1)
                          | _ -> skip_comment (offset + 1) nesting_depth
                        else failwith "Unexpected EOF in comment"
                    | _ -> skip_comment (offset + 1) nesting_depth
                in
                skip_comment (offset + 2) 1
            | _ -> offset
          else offset
      | _ -> offset
  in
  skip_whitespace' offset

let rec skip_whitespace_and_checked_ranges contents offset checked_ranges =
  let offset = skip_whitespace contents offset in
  match checked_ranges with
  | (start, end_) :: checked_ranges when start <= offset ->
    skip_whitespace_and_checked_ranges contents (max offset end_) checked_ranges
  | _ -> offset, checked_ranges

let try_skip_macro_rules contents offset =
  let len = String.length contents in
  let kw = "macro_rules!" in
  let kw_len = String.length kw in
  (* Only allow skipping private crate-local macro_rules! definitions (never #[macro_export]),
     since all expansions within the crate are exhaustively checked by check_bodies and
     check_trait_impls_and_adts. *)
  let has_macro_export_before pos =
    let start = max 0 (pos - 128) in
    let prefix = String.sub contents start (pos - start) in
    let pat = "macro_export" in
    let plen = String.length pat in
    let rec search i =
      if i + plen > String.length prefix then false
      else if String.sub prefix i plen = pat then true
      else search (i + 1)
    in
    search 0
  in
  if offset + kw_len <= len && String.sub contents offset kw_len = kw &&
     not (has_macro_export_before offset) &&
     (offset = 0 || not (match contents.[offset - 1] with 'a'..'z'|'A'..'Z'|'0'..'9'|'_' -> true | _ -> false)) then
    let i = skip_whitespace contents (offset + kw_len) in
    let rec scan_ident j =
      if j < len && (match contents.[j] with 'a'..'z'|'A'..'Z'|'0'..'9'|'_' -> true | _ -> false) then
        scan_ident (j + 1)
      else j
    in
    let j = scan_ident i in
    let name = String.sub contents i (j - i) in
    let k = skip_whitespace contents j in
    if name <> "" && k < len && contents.[k] = '{' then
      let rec skip_braces pos depth =
        if pos >= len then failwith "Unexpected EOF inside macro_rules!"
        else if depth = 0 then pos
        else match contents.[pos] with
        | '/' when pos + 1 < len && (contents.[pos + 1] = '/' || contents.[pos + 1] = '*') ->
          skip_braces (skip_whitespace contents pos) depth
        | '"' ->
          let rec skip_str q =
            if q >= len then failwith "Unexpected EOF in string literal"
            else if contents.[q] = '\\' then skip_str (q + 2)
            else if contents.[q] = '"' then q + 1
            else skip_str (q + 1)
          in
          skip_braces (skip_str (pos + 1)) depth
        | '\'' ->
          (* Lifetime like 'a or char literal like '{' *)
          if pos + 2 < len && contents.[pos + 1] = '\\' then
            let rec skip_chr q =
              if q >= len then failwith "Unexpected EOF in char literal"
              else if contents.[q] = '\'' then q + 1
              else skip_chr (q + 1)
            in
            skip_braces (skip_chr (pos + 2)) depth
          else if pos + 2 < len && contents.[pos + 2] = '\'' then
            skip_braces (pos + 3) depth
          else
            skip_braces (pos + 1) depth
        | '{' -> skip_braces (pos + 1) (depth + 1)
        | '}' -> skip_braces (pos + 1) (depth - 1)
        | _ -> skip_braces (pos + 1) depth
      in
      Some (name, skip_braces (k + 1) 1)
    else None
  else None

(* Checks that the two files are identical, after collapsing whitespace and spans checked by the refinement checker *)
let check_files_match (path0, path1) =
  if !verbosity >= verbosity_body then
    Printf.printf "Checking that, apart from checked functions and comments, %s and %s are identical\n" path0 path1;
  let contents0, line_offsets0 = load_file path0 in
  let contents1, line_offsets1 = load_file path1 in
  let checked_ranges0 =
    List.filter
      (fun ((path, start_line, start_col), (_, end_line, end_col)) ->
        path = path0)
      !original_checked_spans
  in
  let checked_ranges1 =
    List.filter
      (fun ((path, start_line, start_col), (_, end_line, end_col)) ->
        path = path1)
      !verified_checked_spans
  in
  let checked_ranges0 =
    List.map
      (fun ((_, start_line, start_col), (_, end_line, end_col)) ->
        ( line_offsets0.(start_line - 1) + start_col,
          line_offsets0.(end_line - 1) + end_col ))
      checked_ranges0
  in
  let checked_ranges1 =
    List.map
      (fun ((_, start_line, start_col), (_, end_line, end_col)) ->
        ( line_offsets1.(start_line - 1) + start_col,
          line_offsets1.(end_line - 1) + end_col ))
      checked_ranges1
  in
  let checked_ranges0 = List.sort compare checked_ranges0 in
  let checked_ranges1 = List.sort compare checked_ranges1 in
  let rec iter offset0 offset1 checked_ranges0 checked_ranges1 =
    let offset0', checked_ranges0 = skip_whitespace_and_checked_ranges contents0 offset0 checked_ranges0 in
    let offset1', checked_ranges1 = skip_whitespace_and_checked_ranges contents1 offset1 checked_ranges1 in
    if offset0' = offset0 <> (offset1' = offset1) then
      failwith
        (Printf.sprintf
           "Comparing %s to %s: Whitespace mismatch at offset %d/%d" path0 path1
           offset0 offset1);
    let offset0, offset1 = (offset0', offset1') in
    if offset0 = String.length contents0 then
      if offset1 = String.length contents1 then (
        if checked_ranges0 <> [] || checked_ranges1 <> [] then
          failwith
            (Printf.sprintf "Comparing %s to %s: Unused checked ranges remain: %s vs %s"
               path0 path1 (String.concat ", " (List.map (fun (start, end_) -> Printf.sprintf "(%d, %d)" start end_) checked_ranges0))
               (String.concat ", " (List.map (fun (start, end_) -> Printf.sprintf "(%d, %d)" start end_) checked_ranges1)));
        ())
      else
        failwith
          (Printf.sprintf "Comparing %s to %s: Unexpected EOF in %s"
              path0 path1 path1)
    else if offset1 = String.length contents1 then
      failwith
        (Printf.sprintf "Comparing %s to %s: Unexpected EOF in %s" path0
            path1 path0)
    else (
      match try_skip_macro_rules contents0 offset0, try_skip_macro_rules contents1 offset1 with
      | Some (m0, end0), Some (m1, end1) when m0 = m1 ->
        let checked_ranges0 = List.filter (fun (s, _) -> s >= end0) checked_ranges0 in
        let checked_ranges1 = List.filter (fun (s, _) -> s >= end1) checked_ranges1 in
        iter end0 end1 checked_ranges0 checked_ranges1
      | _ ->
        if contents0.[offset0] <> contents1.[offset1] then
          failwith
            (Printf.sprintf
                "Comparing %s to %s: Mismatch at offset %d/%d: %c vs %c"
                path0 path1 offset0 offset1 contents0.[offset0]
                contents1.[offset1]);
        iter (offset0 + 1) (offset1 + 1) checked_ranges0 checked_ranges1)
  in
  iter 0 0 checked_ranges0 checked_ranges1

let check_files_match = memoize check_files_match

let rec check_module module0 module1 =
  let (path0, _, _), _ = decode_span module0.body_span in
  let (path1, _, _), _ = decode_span module1.body_span in
  check_files_match (path0, path1);
  let submodules0 = module0.submodules in
  let submodules1 = module1.submodules in
  List.iter2 check_module submodules0 submodules1

let check_bodies () =
  original_bodies
  |> List.iter @@ fun (def_path, body) ->
     match List.assoc_opt def_path verified_bodies with
     | None ->
        if body.visibility = Restricted then
          () (* If a private function of the original program does not appear in the verified program,
                it must be the case that all calls of that function were inlined. *)
        else
          error
            (Printf.sprintf "Function body %s not found in verified path"
               def_path)
     | Some verified_body -> check_body_refines_body def_path body verified_body

let check_modules () =
  check_files_match (original_path, verified_path);
  let modules0 = original_vf_mir.modules in
  let modules1 = verified_vf_mir.modules in
  List.iter2 check_module modules0 modules1

let check_trait_impls_and_adts () =
  let open Refinement_checker in
  let make_genvs (g0 : (string * generic_param_kind) list) (g1 : (string * generic_param_kind) list) =
    if List.length g0 <> List.length g1 then
      error "Different number of generic parameters";
    let l0, non_l0 = List.partition (fun (_, k) -> k = Lifetime) g0 in
    let l1, non_l1 = List.partition (fun (_, k) -> k = Lifetime) g1 in
    if List.length l0 <> List.length l1 then
      error "Different number of lifetime parameters";
    let lifetimes0 = List.mapi (fun i (n, _) -> (n, Region (Printf.sprintf "'_p%d" i))) l0 in
    let lifetimes1 = List.mapi (fun i (n, _) -> (n, Region (Printf.sprintf "'_p%d" i))) l1 in
    let rec build ts0 ts1 cs0 cs1 a b = match a, b with
      | [], [] ->
        ({lifetimes=lifetimes0; types=ts0; consts=cs0},
         {lifetimes=lifetimes1; types=ts1; consts=cs1})
      | (n0, Type)::r0, (n1, Type)::r1 ->
        let canon = Printf.sprintf "T_p%d" (List.length ts0) in
        build ((n0, Param canon)::ts0) ((n1, Param canon)::ts1) cs0 cs1 r0 r1
      | (n0, Const)::r0, (n1, Const)::r1 ->
        let canon = Printf.sprintf "C_p%d" (List.length cs0) in
        build ts0 ts1 ((n0, ParamConstExpr canon)::cs0) ((n1, ParamConstExpr canon)::cs1) r0 r1
      | _ -> error "Mismatched generic parameter kinds"
    in
    build [("Self", Param "Self")] [("Self", Param "Self")] [] [] non_l0 non_l1
  in
  let check_clauses genv0 cs0 genv1 cs1 =
    let split cs =
      let o, cs = List.partition (function Outlives _ -> true | _ -> false) cs in
      let t, cs = List.partition (function Trait _ -> true | _ -> false) cs in
      let pr, ig = List.partition (function Projection _ -> true | _ -> false) cs in
      (o, t, pr, ig)
    in
    let o0, t0, pr0, ig0 = split cs0 in
    let o1, t1, pr1, ig1 = split cs1 in
    if List.length o0 <> List.length o1 || List.length t0 <> List.length t1 ||
       List.length pr0 <> List.length pr1 || List.length ig0 <> List.length ig1 then
      error "Clause counts do not match";
    List.iter2 (fun c0 c1 -> check_clause_refines_clause genv0 c0 genv1 c1) o0 o1;
    List.iter2 (fun c0 c1 -> check_clause_refines_clause genv0 c0 genv1 c1) t0 t1;
    List.iter2 (fun c0 c1 -> check_clause_refines_clause genv0 c0 genv1 c1) pr0 pr1
  in
  (* Some types cannot be decoded yet (decode_ty fails with "TODO: ..."). An item with
     such a type is accepted only if check_modules compares its source text: it is not
     from a macro expansion and not inside a function body whose refinement was checked
     instead (the text of such bodies is not compared). *)
  let compared_as_text is_from_expansion span checked_spans =
    not is_from_expansion &&
    match span with
      Dummy -> false
    | Regular _ ->
      let (p, l0, c0), (_, l1, c1) = decode_span span in
      not (checked_spans |> List.exists (fun ((q, m0, d0), (_, m1, d1)) ->
        p = q && compare (m0, d0) (l0, c0) <= 0 && compare (l1, c1) (m1, d1) <= 0))
  in
  let unless_undecodable_and_compared_as_text text0 text1 check =
    try check () with
      Failure msg when String.starts_with ~prefix:"TODO: " msg && text0 && text1 -> ()
  in
  let impl_key (ti : trait_impl) =
    (ti.of_trait, ti.self_ty, ti.is_unsafe, ti.is_negative,
     List.sort compare (List.map (fun (it : trait_impl_item) -> it.name) ti.items))
  in
  let orig_impls = List.sort (fun a b -> compare (impl_key a) (impl_key b)) original_vf_mir.trait_impls in
  let verif_impls = List.sort (fun a b -> compare (impl_key a) (impl_key b)) verified_vf_mir.trait_impls in
  if List.length orig_impls <> List.length verif_impls then
    error "Number of trait impls in original and verified crates does not match";
  List.iter2 (fun (ti0 : trait_impl) (ti1 : trait_impl) ->
    if impl_key ti0 <> impl_key ti1 then
      error (Printf.sprintf "Trait impl mismatch: %s for %s" ti0.of_trait ti0.self_ty);
    unless_undecodable_and_compared_as_text
      (compared_as_text ti0.is_from_expansion ti0.span !original_checked_spans)
      (compared_as_text ti1.is_from_expansion ti1.span !verified_checked_spans) @@ fun () ->
    let g0 = List.map decode_generic_param_def ti0.generics in
    let g1 = List.map decode_generic_param_def ti1.generics in
    let genv0, genv1 = make_genvs g0 g1 in
    if List.map (decode_gen_arg genv0) ti0.gen_args <> List.map (decode_gen_arg genv1) ti1.gen_args then
      error (Printf.sprintf "Trait impl generic arguments mismatch: %s for %s" ti0.of_trait ti0.self_ty);
    check_clauses genv0 ti0.clauses genv1 ti1.clauses
  ) orig_impls verif_impls;
  let rec ind_list_to_list = function
    | Nil -> []
    | Cons {h; t} -> h :: ind_list_to_list t
  in
  let orig_adts = List.sort (fun (a : adt_def) (b : adt_def) -> compare a.id.name b.id.name) (ind_list_to_list original_vf_mir.adt_defs) in
  let verif_adts = List.sort (fun (a : adt_def) (b : adt_def) -> compare a.id.name b.id.name) (ind_list_to_list verified_vf_mir.adt_defs) in
  if List.length orig_adts <> List.length verif_adts then
    error "Number of ADT definitions in original and verified crates does not match";
  List.iter2 (fun (a0 : adt_def) (a1 : adt_def) ->
    if (a0.id.name, a0.kind, a0.vis, a0.is_local, a0.is_repr_c, a0.implements_drop, a0.variances) <>
       (a1.id.name, a1.kind, a1.vis, a1.is_local, a1.is_repr_c, a1.implements_drop, a1.variances) then
      error (Printf.sprintf "ADT header mismatch: %s" a0.id.name);
    (* A non-local ADT is the same definition (from the same dependency) on both sides. *)
    unless_undecodable_and_compared_as_text
      (not a0.is_local || compared_as_text a0.is_from_expansion a0.def_span !original_checked_spans)
      (not a1.is_local || compared_as_text a1.is_from_expansion a1.def_span !verified_checked_spans) @@ fun () ->
    let g0 = List.map decode_hir_generic_param a0.hir_generics.params in
    let g1 = List.map decode_hir_generic_param a1.hir_generics.params in
    let genv0, genv1 = make_genvs g0 g1 in
    check_clauses genv0 a0.clauses genv1 a1.clauses;
    let summarize_variants genv vs =
      List.map (fun (v : variant_def) ->
        (v.name, List.map (fun (f : variant_def_field_def) -> (f.name, f.vis, decode_ty genv f.ty)) v.fields)
      ) vs
    in
    if summarize_variants genv0 a0.variants <> summarize_variants genv1 a1.variants then
      error (Printf.sprintf "ADT variants/fields mismatch: %s" a0.id.name)
  ) orig_adts verif_adts;
  let non_closure_names bodies =
    List.sort compare
      (List.filter_map (fun (b : body) -> if b.def_kind = Closure || String.ends_with ~suffix:"__VeriFast_wrapper" b.def_path then None else Some b.def_path) bodies)
  in
  let orig_body_names = non_closure_names original_vf_mir.bodies in
  let verif_body_names = non_closure_names verified_vf_mir.bodies in
  if orig_body_names <> verif_body_names then
    error "Set of non-closure MIR bodies in original and verified crates do not match"

let () =
  try
    check_bodies ();
    check_trait_impls_and_adts ();
    check_modules ();
    Printf.printf "No refinement errors found\n"
  with RefinementCheckFailure msg ->
    print_endline msg;
    exit 1
    
