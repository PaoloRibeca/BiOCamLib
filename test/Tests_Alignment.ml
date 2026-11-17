(*
    Tests_Alignment.ml -- (c) 2026 Paolo Ribeca, <paolo.ribeca@gmail.com>

    This file is part of BiOCamLib, the OCaml foundations upon which
    a number of the bioinformatics tools I developed are built.

    Tests_Alignment.ml exercises the routines of Alignment, which so
    far are the binding to Myers' bit-parallel algorithm: a pattern
    planted in a text with a known number of
    edits must be found at that distance and where it ends, a
    bound must be kept, and the queries given packed two bits a base
    must answer as the same queries given as strings do.

    This program was designed and developed by the author(s),
    with the assistance of the following AI tool(s):
      2026 Claude (Anthropic).
    The final logic and implementation were reviewed and verified in
    their entirety by the author(s).

    This program is free software: you can redistribute it and/or modify
    it under the terms of the GNU General Public License as published by
    the Free Software Foundation, either version 3 of the License, or
    (at your option) any later version.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    GNU General Public License for more details.

    You should have received a copy of the GNU General Public License
    along with this program.  If not, see <https://www.gnu.org/licenses/>.
*)

open BiOCamLib

module Myers = Alignment.Myers

(* A sequence that is the same at every run, from a generator of its own *)
let random =
  let state = ref 12345 in
  fun n ->
    String.init n
      (fun _ ->
        state := ((!state * 1103515245) + 12345) land 0x3FFFFFFF;
        "ACGT".[(!state lsr 16) land 3])

(* The base that follows another, so that a substitution always changes it *)
let next = function
  | 'A' -> 'C'
  | 'C' -> 'G'
  | 'G' -> 'T'
  | _ -> 'A'

let substituted s places = String.mapi (fun i c -> if List.mem i places then next c else c) s

let show (distances, positions) =
  Array.to_list (Array.map2 (fun d p -> Printf.sprintf "%d@%d" d p) distances positions)
  |> String.concat " "

(* Where nothing is found within the bound the distance is -1 and the position is
   not one to read, so only the distances are shown *)
let distances (distances, _) =
  Array.to_list (Array.map string_of_int distances) |> String.concat " "

let test_strings () =
  Testing.section "A pattern searched for in strings" (fun () ->
    let pattern = random 20 in
    let text = "TTTTT" ^ pattern ^ "GGGGG" in
    Testing.check_string "an exact occurrence is at distance nought, ending where it ends"
      ~expected:"0@24" (show (Myers.distance ~max_distance:5 pattern [| text |]));
    Testing.check_string "a substitution costs one"
      ~expected:"1@24"
      (show (Myers.distance ~max_distance:5 (substituted pattern [ 7 ]) [| text |]));
    Testing.check_string "a base missing from the pattern costs one"
      ~expected:"1@24"
      (show
         (Myers.distance ~max_distance:5 (String.sub pattern 0 9 ^ String.sub pattern 10 10)
            [| text |]));
    Testing.check_string "a base more in the pattern costs one"
      ~expected:"1@24"
      (show
         (Myers.distance ~max_distance:5
            (String.sub pattern 0 9 ^ "A" ^ String.sub pattern 9 11) [| text |]));
    Testing.check_string "nothing within the bound is no match"
      ~expected:"-1"
      (distances
         (Myers.distance ~max_distance:2 (substituted pattern [ 2; 7; 12; 17 ]) [| text |]));
    Testing.check_string "and the same four substitutions are found when the bound allows them"
      ~expected:"4@24"
      (show (Myers.distance ~max_distance:4 (substituted pattern [ 2; 7; 12; 17 ]) [| text |]));
    Testing.check_string "every query is answered, in the order given"
      ~expected:"0@24 0@19 1@19"
      (show
         (Myers.distance ~max_distance:5 pattern
            [| text; pattern; substituted pattern [ 3 ] |]));
    (* Without a bound the routine looks up to a distance of 63, and to do so it
       reckons with more words than a pattern this short has, after which it reports
       nothing at all: any pattern of 64 bases or fewer is lost this way *)
    Testing.check_string
      ~known_bug:"a pattern of one word is never found when no bound is given"
      "an exact occurrence of a short pattern is found without a bound"
      ~expected:"0@24" (show (Myers.distance pattern [| text |])))

(* The queries are taken as a pile: a query is answered only if its distance is
   among the best few that any of them reached, as many more as asked for *)
let test_strata () =
  Testing.section "Queries beyond the best strata" (fun () ->
    let pattern = random 40 in
    let pile =
      [| substituted pattern [ 5; 15; 25 ]; substituted pattern [ 30 ]; pattern;
         substituted pattern [ 12 ] |] in
    Testing.check_string "are all answered when every stratum is wanted"
      ~expected:"3 1 0 1" (distances (Myers.distance ~max_distance:10 pattern pile));
    Testing.check_string "only the best when no further stratum is"
      ~expected:"-1 -1 0 -1"
      (distances (Myers.distance ~max_distance:10 ~max_additional_strata:0 pattern pile));
    Testing.check_string "and the best two with one more"
      ~expected:"-1 1 0 1"
      (distances (Myers.distance ~max_distance:10 ~max_additional_strata:1 pattern pile)))

(* A pattern longer than a machine word, which is where the blocks of the
   algorithm begin to matter *)
let test_long () =
  Testing.section "A pattern of several words" (fun () ->
    let pattern = random 150 and left = random 70 and right = random 80 in
    let text = left ^ pattern ^ right in
    Testing.check_string "is found exactly, with a bound or without"
      ~expected:"0@219 0@219"
      (show (Myers.distance pattern [| text |])
       ^ " " ^ show (Myers.distance ~max_distance:30 pattern [| text |]));
    let places = [ 5; 20; 33; 47; 64; 65; 90; 111; 128; 148 ] in
    Testing.check_string "and with ten substitutions across its words, at distance ten"
      ~expected:"10@219"
      (show (Myers.distance ~max_distance:30 (substituted pattern places) [| text |]));
    Testing.check_string "which a bound of nine refuses"
      ~expected:"-1"
      (distances (Myers.distance ~max_distance:9 (substituted pattern places) [| text |])))

(* The queries as spans into bases packed two bits each, the base at place p in
   the byte p / 4 and two bits further up for each place within it *)
let test_packed () =
  Testing.section "The same queries, packed two bits a base" (fun () ->
    let pattern = random 150 in
    let texts =
      [| random 40 ^ pattern ^ random 60; random 250;
         random 13 ^ substituted pattern [ 10; 75; 140 ] ^ random 31 |] in
    let all = String.concat "" (Array.to_list texts) in
    let packed =
      Bigarray.Array1.create Bigarray.int8_unsigned Bigarray.c_layout
        ((String.length all + 3) / 4) in
    Bigarray.Array1.fill packed 0;
    String.iteri
      (fun p c ->
        let code = String.index "ACGT" c in
        packed.{p / 4} <- packed.{p / 4} lor (code lsl (2 * (p land 3))))
      all;
    let offsets = Array.make (2 * Array.length texts) 0 and at = ref 0 in
    Array.iteri
      (fun i text ->
        offsets.(2 * i) <- !at;
        offsets.((2 * i) + 1) <- String.length text;
        at := !at + String.length text)
      texts;
    Testing.check_string "answer as the strings do"
      ~expected:(show (Myers.distance ~max_distance:20 pattern texts))
      (show (Myers.distance_packed ~max_distance:20 pattern packed offsets));
    Testing.check_string "and as they should"
      ~expected:"0 -1 3" (distances (Myers.distance ~max_distance:20 pattern texts)))

(* More queries than the routine takes to be worth several threads, which must
   change nothing whether or not the library was compiled to use them *)
let test_threads () =
  Testing.section "Many queries, on one thread and on several" (fun () ->
    let pattern = random 60 in
    let texts =
      Array.init 12000
        (fun i ->
          random (10 + (i mod 7)) ^ substituted pattern (if i mod 3 = 0 then [ i mod 60 ] else [])
          ^ random 12) in
    Testing.check_bool "give the same answers"
      ~expected:true
      (Myers.distance ~max_distance:5 ~threads:1 pattern texts
       = Myers.distance ~max_distance:5 ~threads:4 pattern texts);
    Testing.check_bool "and the right ones"
      ~expected:true
      (let distances, positions = Myers.distance ~max_distance:5 pattern texts in
       Array.for_all Fun.id
         (Array.mapi
            (fun i d -> d = (if i mod 3 = 0 then 1 else 0) && positions.(i) = 69 + (i mod 7))
            distances)))

let run () =
  test_strings ();
  test_strata ();
  test_long ();
  test_packed ();
  test_threads ()

