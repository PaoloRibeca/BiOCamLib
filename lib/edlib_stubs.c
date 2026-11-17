/*
    edlib_stubs.c -- (c) 2026 Paolo Ribeca, <paolo.ribeca@gmail.com>

    This file is part of BiOCamLib, the OCaml foundations upon which
    a number of the bioinformatics tools I developed are built.

    OCaml binding of edlibAlign, the one entry point of edlib (Sosic & Sikic,
    Bioinformatics 2017; MIT licence, see edlib.LICENSE; vendored verbatim
    from https://github.com/Martinsos/edlib at tag v1.2.7, commit ec2310e).
    Both sequences are passed as OCaml strings with an offset and a length,
    so that windows of them can be aligned without copying.  Only scalars
    come back from an alignment that is not asked for its path: the
    distance, the first end location, the first start location when asked
    for, and the number of locations; edlib's own arrays are freed here.
    It came from Gimlet.
    edlib allocates with unchecked new/malloc: out of memory is a process
    abort, not an exception.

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
    along with this program.  If not, see <http://www.gnu.org/licenses/>.
*/

#include <limits.h>

#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <caml/fail.h>

#include "edlib.h"

/* query, query offset, query length, target, target offset, target length,
   k, mode (0 global, 1 prefix, 2 infix), task (0 distance, 1 locations).
   Returns (distance, end, start, locations), distance -1 when it exceeds k.
   The window bounds are checked on the OCaml side; here every scalar is read
   at its full width and refused if it does not fit edlib's int arguments,
   and k is clamped to the longer input, the largest distance possible, so
   that no value close to INT_MAX ever reaches edlib's arithmetic on k + 1.
   A negative k would mean unbounded to edlib and is refused instead */
CAMLprim value caml_edlib_align(value vq, value vqoff, value vqlen, value vt, value vtoff,
                                value vtlen, value vk, value vmode, value vtask)
{
  CAMLparam5(vq, vqoff, vqlen, vt, vtoff);
  CAMLxparam4(vtlen, vk, vmode, vtask);
  CAMLlocal1(res);
  intnat qoff = Long_val(vqoff), qlen = Long_val(vqlen), toff = Long_val(vtoff),
    tlen = Long_val(vtlen), k = Long_val(vk);
  intnat longest = qlen > tlen ? qlen : tlen;
  EdlibAlignMode mode;
  EdlibAlignTask task;
  EdlibAlignResult r;
  int d = -1, e = -1, s = -1, n = 0;
  if (qoff < 0 || qlen < 0 || toff < 0 || tlen < 0 || qoff > INT_MAX || qlen > INT_MAX
      || toff > INT_MAX || tlen > INT_MAX)
    caml_invalid_argument("caml_edlib_align: window beyond edlib's range");
  if (k < 0)
    caml_invalid_argument("caml_edlib_align: negative bound");
  if (k > longest)
    k = longest;
  switch (Int_val(vmode)) {
    case 0: mode = EDLIB_MODE_NW; break;
    case 1: mode = EDLIB_MODE_SHW; break;
    default: mode = EDLIB_MODE_HW; break;
  }
  task = Int_val(vtask) == 0 ? EDLIB_TASK_DISTANCE : EDLIB_TASK_LOC;
  r = edlibAlign(String_val(vq) + qoff, (int) qlen, String_val(vt) + toff, (int) tlen,
                 edlibNewAlignConfig((int) k, mode, task, NULL, 0));
  if (r.status != EDLIB_STATUS_OK) {
    edlibFreeAlignResult(r);
    caml_failwith("caml_edlib_align: edlib reported an error");
  }
  if (r.editDistance >= 0 && r.editDistance <= k) {
    d = r.editDistance;
    n = r.numLocations;
    if (n > 0) {
      e = r.endLocations[0];
      if (r.startLocations != NULL)
        s = r.startLocations[0];
    }
  }
  edlibFreeAlignResult(r);
  res = caml_alloc_tuple(4);
  Store_field(res, 0, Val_int(d));
  Store_field(res, 1, Val_int(e));
  Store_field(res, 2, Val_int(s));
  Store_field(res, 3, Val_int(n));
  CAMLreturn(res);
}

/* query, target, k.  The global alignment of the two whole strings together with
   its path, as (distance, operations): one byte per operation, in edlib's codes
   (see EDLIB_EDOP_* in edlib.h), and distance -1 with no operations when the
   distance exceeds k.  Empty strings are refused on the OCaml side, edlib
   returning no path for them */
CAMLprim value caml_edlib_global_path(value vq, value vt, value vk)
{
  CAMLparam3(vq, vt, vk);
  CAMLlocal2(res, ops);
  intnat qlen = caml_string_length(vq), tlen = caml_string_length(vt), k = Long_val(vk);
  intnat longest = qlen > tlen ? qlen : tlen;
  EdlibAlignResult r;
  int d = -1;
  if (qlen > INT_MAX || tlen > INT_MAX)
    caml_invalid_argument("caml_edlib_global_path: sequence beyond edlib's range");
  if (k < 0)
    caml_invalid_argument("caml_edlib_global_path: negative bound");
  if (k > longest)
    k = longest;
  r = edlibAlign(String_val(vq), (int) qlen, String_val(vt), (int) tlen,
                 edlibNewAlignConfig((int) k, EDLIB_MODE_NW, EDLIB_TASK_PATH, NULL, 0));
  if (r.status != EDLIB_STATUS_OK) {
    edlibFreeAlignResult(r);
    caml_failwith("caml_edlib_global_path: edlib reported an error");
  }
  if (r.editDistance >= 0 && r.editDistance <= k && r.alignment != NULL) {
    d = r.editDistance;
    ops = caml_alloc_initialized_string(r.alignmentLength, (const char *) r.alignment);
  } else
    ops = caml_alloc_string(0);
  edlibFreeAlignResult(r);
  res = caml_alloc_tuple(2);
  Store_field(res, 0, Val_int(d));
  Store_field(res, 1, ops);
  CAMLreturn(res);
}

/* query, target, k.  The alignment of the whole query to a stretch of the target with
   the fewest edits, with its path: (distance, first, last, operations), the stretch being
   the target's [first, last] and the operations as in caml_edlib_global_path, and
   distance -1 with no operations when the distance exceeds k */
CAMLprim value caml_edlib_infix_path(value vq, value vt, value vk)
{
  CAMLparam3(vq, vt, vk);
  CAMLlocal2(res, ops);
  intnat qlen = caml_string_length(vq), tlen = caml_string_length(vt), k = Long_val(vk);
  intnat longest = qlen > tlen ? qlen : tlen;
  EdlibAlignResult r;
  int d = -1, s = -1, e = -1;
  if (qlen > INT_MAX || tlen > INT_MAX)
    caml_invalid_argument("caml_edlib_infix_path: sequence beyond edlib's range");
  if (k < 0)
    caml_invalid_argument("caml_edlib_infix_path: negative bound");
  if (k > longest)
    k = longest;
  r = edlibAlign(String_val(vq), (int) qlen, String_val(vt), (int) tlen,
                 edlibNewAlignConfig((int) k, EDLIB_MODE_HW, EDLIB_TASK_PATH, NULL, 0));
  if (r.status != EDLIB_STATUS_OK) {
    edlibFreeAlignResult(r);
    caml_failwith("caml_edlib_infix_path: edlib reported an error");
  }
  if (r.editDistance >= 0 && r.editDistance <= k && r.alignment != NULL && r.numLocations > 0) {
    d = r.editDistance;
    e = r.endLocations[0];
    s = r.startLocations != NULL ? r.startLocations[0] : -1;
    ops = caml_alloc_initialized_string(r.alignmentLength, (const char *) r.alignment);
  } else
    ops = caml_alloc_string(0);
  edlibFreeAlignResult(r);
  res = caml_alloc_tuple(4);
  Store_field(res, 0, Val_int(d));
  Store_field(res, 1, Val_int(s));
  Store_field(res, 2, Val_int(e));
  Store_field(res, 3, ops);
  CAMLreturn(res);
}

CAMLprim value caml_edlib_align_byte(value *argv, int argn)
{
  (void) argn;
  return caml_edlib_align(argv[0], argv[1], argv[2], argv[3], argv[4], argv[5], argv[6], argv[7],
                          argv[8]);
}
