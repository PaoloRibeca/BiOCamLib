/*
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
*/

#include <assert.h>
#include "myers.h"
#define CAML_NAME_SPACE
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <caml/bigarray.h>
//#include <caml/fail.h>

CAMLprim value Myers_Distance(
    value max_distance,value max_additional_strata,value query,value o_sequences,value num_threads) {
  CAMLparam5(max_distance,max_additional_strata,query,o_sequences,num_threads);
  CAMLlocal3(o_distances,o_positions,res);
  const size_t n=(size_t)Wosize_val(o_sequences);
  const char** c_sequences=calloc(n,sizeof(char*));
  size_t i;
  for (i=0;i<n;++i)
    c_sequences[i]=String_val(Field(o_sequences,i));
  int64_t* const c_distances=calloc(n,sizeof(int64_t)),* const c_positions=calloc(n,sizeof(int64_t));
  gt_bpm_get_distances_bounded(String_val(query),c_sequences,n,(uint64_t)Int_val(max_distance),
                               (uint64_t)Int_val(max_additional_strata),(uint64_t)Int_val(num_threads),
                               c_distances,c_positions);
  free(c_sequences);
  o_distances=caml_alloc(n,0);
  o_positions=caml_alloc(n,0);
  for (i=0;i<n;++i) {
    Store_field(o_distances,i,Val_int((int)(c_distances[i])));
    Store_field(o_positions,i,Val_int((int)(c_positions[i])));
  }
  free(c_distances);
  free(c_positions);
  res=caml_alloc(2,0);
  Store_field(res,0,o_distances);
  Store_field(res,1,o_positions);
  CAMLreturn(res);
}

// The queries are given not as unpacked strings but as spans into a 2-bit-packed Bigarray: a tuple
// (packed, offsets), where offsets alternates the (start, length) in bases of each query. Here they
// are unpacked -- one scratch buffer for the whole pile, each query '\0'-terminated as gt_bpm wants
// -- so the caller need not turn a deep pile into an array of OCaml strings just to measure it.
CAMLprim value Myers_Distance_Packed(
    value max_distance,value max_additional_strata,value query,value packed_and_offsets,value num_threads) {
  CAMLparam5(max_distance,max_additional_strata,query,packed_and_offsets,num_threads);
  CAMLlocal3(o_distances,o_positions,res);
  const uint8_t* const packed=(const uint8_t*)Caml_ba_data_val(Field(packed_and_offsets,0));
  const value offsets=Field(packed_and_offsets,1);
  const size_t n=(size_t)Wosize_val(offsets)/2;
  static const char SYM[4]={'A','C','G','T'};
  size_t total=0,i;
  for (i=0;i<n;++i)
    total+=(size_t)Long_val(Field(offsets,2*i+1))+1;
  char* const scratch=malloc(total);
  const char** const c_sequences=calloc(n,sizeof(char*));
  size_t off=0;
  for (i=0;i<n;++i) {
    const size_t start=(size_t)Long_val(Field(offsets,2*i)),len=(size_t)Long_val(Field(offsets,2*i+1));
    char* const buf=scratch+off;
    size_t j;
    for (j=0;j<len;++j) {
      const size_t p=start+j;
      buf[j]=SYM[(packed[p>>2]>>((p&3)<<1))&3];
    }
    buf[len]='\0';
    c_sequences[i]=buf;
    off+=len+1;
  }
  int64_t* const c_distances=calloc(n,sizeof(int64_t)),* const c_positions=calloc(n,sizeof(int64_t));
  gt_bpm_get_distances_bounded(String_val(query),c_sequences,n,(uint64_t)Int_val(max_distance),
                               (uint64_t)Int_val(max_additional_strata),(uint64_t)Int_val(num_threads),
                               c_distances,c_positions);
  free(scratch);
  free(c_sequences);
  o_distances=caml_alloc(n,0);
  o_positions=caml_alloc(n,0);
  for (i=0;i<n;++i) {
    Store_field(o_distances,i,Val_int((int)(c_distances[i])));
    Store_field(o_positions,i,Val_int((int)(c_positions[i])));
  }
  free(c_distances);
  free(c_positions);
  res=caml_alloc(2,0);
  Store_field(res,0,o_distances);
  Store_field(res,1,o_positions);
  CAMLreturn(res);
}

