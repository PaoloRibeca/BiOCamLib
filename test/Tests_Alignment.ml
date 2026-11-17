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
    (* A bound wider than the pattern is long, or none at all, once had the routine
       work on more words than a pattern this short has, past the end of what it holds *)
    Testing.check_string "an exact occurrence of a short pattern is found without a bound"
      ~expected:"0@24" (show (Myers.distance pattern [| text |]));
    Testing.check_string "and with a bound several times its length"
      ~expected:"0@24 1@24"
      (show (Myers.distance ~max_distance:100 pattern [| text |])
       ^ " " ^ show (Myers.distance ~max_distance:100 (substituted pattern [ 7 ]) [| text |])))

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

(* The least number of edits at which a pattern occurs in a text and the first place
   such an occurrence ends, by the table every textbook has: a row a base of the
   text, a column a base of the pattern, and nothing clever *)
let by_table pattern text =
  let m = String.length pattern and n = String.length text in
  let previous = Array.init (m + 1) Fun.id and current = Array.make (m + 1) 0 in
  let best = ref max_int and where = ref (-1) in
  for j = 1 to n do
    current.(0) <- 0;
    for i = 1 to m do
      current.(i) <-
        min
          (min (previous.(i) + 1) (current.(i - 1) + 1))
          (previous.(i - 1) + if pattern.[i - 1] = text.[j - 1] then 0 else 1)
    done;
    if current.(m) < !best then begin
      best := current.(m);
      where := j - 1
    end;
    Array.blit current 0 previous 0 (m + 1)
  done;
  !best, !where

(* Patterns of five bases to four hundred, each planted in a text with up to half its
   bases changed and sometimes a base dropped or added, so that the distances run
   from nought to well past what one machine word counts *)
let test_against_the_table () =
  Testing.section "Against the table of the textbook" (fun () ->
    let wrong = ref 0 and refused = ref 0 and unrefused = ref 0 and furthest = ref 0
    and shortest = ref max_int in
    for case = 0 to 199 do
      let m = 5 + (case * 37 mod 395) in
      let pattern = random m in
      let edits = case * 53 mod ((m / 2) + 1) in
      let changed =
        substituted pattern (List.init edits (fun i -> i * m / (max 1 edits))) in
      let planted =
        match case mod 3 with
        | 0 -> String.sub changed 0 (m / 2) ^ String.sub changed ((m / 2) + 1) (m - (m / 2) - 1)
        | 1 -> String.sub changed 0 (m / 2) ^ "T" ^ String.sub changed (m / 2) (m - (m / 2))
        | _ -> changed in
      let text = random (case mod 50) ^ planted ^ random ((case mod 31) + 1) in
      let distance, where = by_table pattern text in
      furthest := max !furthest distance;
      if distance = 0 then shortest := min !shortest m;
      (match Myers.distance pattern [| text |] with
       | [| d |], [| p |] when d = distance && p = where -> ()
       | _ -> incr wrong);
      (match Myers.distance ~max_distance:distance pattern [| text |] with
       | [| d |], [| p |] when d = distance && p = where -> ()
       | _ -> incr refused);
      if distance > 0 then
        match Myers.distance ~max_distance:(distance - 1) pattern [| text |] with
        | [| -1 |], _ -> ()
        | _ -> incr unrefused
    done;
    Testing.check_int "no case is answered otherwise without a bound" ~expected:0 !wrong;
    Testing.check_int "nor with a bound of exactly its distance" ~expected:0 !refused;
    Testing.check_int "and none is found with a bound one short of it" ~expected:0 !unrefused;
    Testing.check_bool "the cases reach distances that one word does not count"
      ~expected:true (!furthest > 100))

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
    Testing.check_bool "and the ones the table gives"
      ~expected:true
      (let distances, positions = Myers.distance ~max_distance:5 pattern texts in
       Array.for_all Fun.id
         (Array.mapi (fun i d -> (d, positions.(i)) = by_table pattern texts.(i)) distances)))

let run () =
  test_strings ();
  test_strata ();
  test_long ();
  test_against_the_table ();
  test_packed ();
  test_threads ()

