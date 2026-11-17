(*
    Alignment.ml -- (c) 2023-2026 Paolo Ribeca, <paolo.ribeca@gmail.com>

    This file is part of BiOCamLib, the OCaml foundations upon which
    a number of the bioinformatics tools I developed are built.

    Alignment.ml gathers the routines that compare one sequence with
    another base by base.  Myers binds Myers' bit-parallel algorithm
    for the Levenshtein distance, as excerpted from the gemtools
    library in myers.c: a pattern is searched for in each of a number
    of sequences, and what comes back is the least distance at which
    it occurs in each and where its occurrence ends.  It came from
    NINJA.  Edlib binds edlib, vendored in edlib.cpp: a query
    aligned to the whole of a target, to a prefix of it or to a
    stretch within it, with the places the alignment touches and,
    where it is asked for, the alignment itself.  It came from Gimlet.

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

open Better

module Myers =
  struct
    (* Arguments are: maximum distance, maximum number of additional strata
        in addition to the best one, pattern, queries, number of threads.
       It returns distances and position of matches, a position being where in the
        query the match ends.
       A distance of -1 means infinite, i.e. that no match has been found, and the
        position beside it is then not one to read.
       Defaults for maximum distance and maximum additional strata are also -1, which
        is no bound at all: a distance is never larger than the pattern is long.
       The queries are taken as a pile: one is answered only if its distance is among
        the best that any of them reached, as many further strata as asked for.
       The routine runs on one thread unless the library is compiled with OpenMP *)
    external distance:
      int -> int -> string -> string array -> int -> int array * int array = "Myers_Distance"
    let distance ?(max_distance = -1) ?(max_additional_strata = -1) ?(threads = 1) pattern queries =
      distance max_distance max_additional_strata pattern queries threads
    (* The same, but the queries are spans into a 2-bit-packed Bigarray: an offsets array of
        alternating (start, length) base positions into the packed blob, which the C side unpacks
        itself, so a deep pile need not first be turned into an array of strings *)
    external distance_packed:
      int -> int -> string ->
        ((int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t * int array) ->
        int -> int array * int array = "Myers_Distance_Packed"
    let distance_packed
        ?(max_distance = -1) ?(max_additional_strata = -1) ?(threads = 1) pattern packed offsets =
      distance_packed max_distance max_additional_strata pattern (packed, offsets) threads
  end

module Edlib:
  sig
    (* Global: both ends of the target fixed.  Prefix: the target may extend past
       the query at no cost.  Infix: the target may extend on both sides *)
    type mode = Global | Prefix | Infix
    (* Whether start locations are computed.  For Global and Prefix the start is
       always 0 and costs nothing; for Infix it costs one reversed prefix
       alignment PER TIED END, which on low-complexity windows can be thousands *)
    type task = Distance | Locations
    type result = {
      distance: int;
      (* Index of the last target character consumed.  -1 when the query aligns
         entirely before the target, at distance |query| -- except that edlib can
         only report that position when |query| is not a multiple of 64, in which
         case the same alignment is reported at index 0 with one tie fewer *)
      last: int;
      (* Index of the first target character consumed, -1 when not computed *)
      first: int;
      (* How many target positions tie for the distance *)
      ties: int
    }
    (* [align ~k ~mode ~task query target], on the windows selected by the
       optional offsets and lengths: None when the distance exceeds [k], which
       is inclusive.  An empty window is answered None as well *)
    val align:
      ?query_from:int -> ?query_length:int -> ?target_from:int -> ?target_length:int ->
        k:int -> mode:mode -> task:task -> string -> string -> result option
    (* [global_path ~k query target]: the distance between the two whole strings
       and an alignment achieving it, one byte per operation in edlib's codes,
       or None when the distance exceeds [k] or either string is empty *)
    val global_path: k:int -> string -> string -> (int * string) option
    (* [infix_path ~k query target]: the alignment of the whole of [query] to a stretch of
       [target] with the fewest edits, as the distance, the first and last positions of the
       stretch in [target] and an alignment achieving it, one byte per operation in edlib's
       codes, or None when the distance exceeds [k] or either string is empty *)
    val infix_path: k:int -> string -> string -> (int * int * int * string) option
  end
= struct
    type mode = Global | Prefix | Infix
    type task = Distance | Locations
    type result = { distance: int; last: int; first: int; ties: int }
    external align_raw:
      string -> int -> int -> string -> int -> int -> int -> int -> int -> int * int * int * int
      = "caml_edlib_align_byte" "caml_edlib_align"
    let align ?(query_from = 0) ?query_length ?(target_from = 0) ?target_length ~k ~mode ~task
        query target =
      let window name s from length =
        let n = String.length s in
        let length = Option.value length ~default:(n - from) in
        (* Written so that no sum can overflow *)
        if from < 0 || length < 0 || from > n - length then
          Exception.raise __FUNCTION__ Algorithm
            (Printf.sprintf "Invalid %s window [%d,%d) in a string of length %d" name from
               (from + length) n);
        length in
      let qlen = window "query" query query_from query_length
      and tlen = window "target" target target_from target_length in
      if k < 0 then
        Exception.raise __FUNCTION__ Algorithm (Printf.sprintf "Invalid distance bound %d" k);
      if qlen = 0 || tlen = 0 then
        None
      else begin
        let mode = match mode with Global -> 0 | Prefix -> 1 | Infix -> 2
        and task = match task with Distance -> 0 | Locations -> 1 in
        let d, e, s, n =
          align_raw query query_from qlen target target_from tlen k mode task in
        if d < 0 then None else Some { distance = d; last = e; first = s; ties = n }
      end
    external global_path_raw: string -> string -> int -> int * string = "caml_edlib_global_path"
    let global_path ~k query target =
      if k < 0 then
        Exception.raise __FUNCTION__ Algorithm (Printf.sprintf "Invalid distance bound %d" k);
      if query = "" || target = "" then
        None
      else begin
        let d, ops = global_path_raw query target k in
        if d < 0 then None else Some (d, ops)
      end
    external infix_path_raw: string -> string -> int -> int * int * int * string
      = "caml_edlib_infix_path"
    let infix_path ~k query target =
      if k < 0 then
        Exception.raise __FUNCTION__ Algorithm (Printf.sprintf "Invalid distance bound %d" k);
      if query = "" || target = "" then
        None
      else begin
        let d, first, last, ops = infix_path_raw query target k in
        if d < 0 || first < 0 then None else Some (d, first, last, ops)
      end
  end

