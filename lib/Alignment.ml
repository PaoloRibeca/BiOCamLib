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
    NINJA.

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

module Myers =
  struct
    (* Arguments are: maximum distance, maximum number of additional strata
        in addition to the best one, pattern, queries, number of threads.
       It returns distances and position of matches, a position being where in the
        query the match ends.
       A distance of -1 means infinite, i.e. that no match has been found, and the
        position beside it is then not one to read.
       Defaults for maximum distance and maximum additional strata are also -1, which
        the routine takes as 63: that is the largest distance it reckons with, and no
        larger one may be asked for.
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

