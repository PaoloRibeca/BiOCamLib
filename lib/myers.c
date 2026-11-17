/*
  myers.c -- (c) 2023      Paolo Ribeca, <paolo.ribeca@gmail.com>
             (c) 2012-2017 Santiago Marco-Sola <santiagomsola@gmail.com>
                           et al.

  myers.c implements Myers' bit-parallel algorithm to compute the
  Levenshtein distance between two strings.

  It is a minimal excerpt from the gemtools library,
  <https://github.com/gemtools/gemtools>.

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

#include "myers.h"

#include <stdlib.h>
#include <string.h>
#include <stdio.h>
#include <assert.h>
/* For PRIu64, which the memory-allocation error messages are written with */
#include <inttypes.h>
// OpenMP is used where the compiler is told to, with -fopenmp: without it the
// directives below are ignored and the same code runs on one thread, so that
// nothing that links this library has to bring an OpenMP runtime with it.
#ifdef _OPENMP
#include <omp.h>
#endif

#define GT_INLINE static inline

// Basic definitions

#define gt_expect_true(condition) __builtin_expect((condition),1)
#define gt_expect_false(condition) __builtin_expect((condition),0)

// Error handling

FILE* gt_error_stream=NULL;
GT_INLINE FILE* gt_error_get_stream() {
  return (gt_error_stream!=NULL) ? gt_error_stream : stderr;
}

// Source basename
#define GT_ERROR_BASENAME(S) \
  ({ const char* const slash=strrchr((S),'/'); \
      slash ? slash + 1 : (S); })
#define GT_LABEL_FATAL_ERROR "Fatal error"
#define GT_QUOTE(value) #value

#define gt_report_error__exit(gt_label,gt_error_name,exit_code,args...) \
  do { \
    FILE* const error_stream=gt_error_get_stream(); \
    fprintf(error_stream,gt_label" (%s:%d,%s): "GT_ERROR_##gt_error_name"\n", \
      GT_ERROR_BASENAME(__FILE__),__LINE__,__func__, ##args); \
    fflush(error_stream); \
    exit(exit_code); \
  } while (0)
#define gt_fatal_error(gt_error_name,args...) \
  gt_report_error__exit(GT_LABEL_FATAL_ERROR,gt_error_name,1,##args)
#define gt_cond_fatal_error(condition,gt_error_name,args...) \
  do { \
    if (gt_expect_false(condition)){ \
      gt_fatal_error(gt_error_name,##args); \
    } \
  } while (0)
#define gt_fatal_check(condition,gt_error_name,args...) gt_cond_fatal_error(condition,gt_error_name,##args)

typedef int32_t gt_status;

#define GT_ERROR_ZERO "Variable %s must be non-zero"
#define GT_ERROR_NULL_HANDLE "Null handle %s"

#ifndef GT_NO_CONSISTENCY_CHECKS
  #define GT_NULL_CHECK(object) gt_fatal_check((object)==NULL,NULL_HANDLE,((char*)GT_QUOTE(object)))
  #define GT_ZERO_CHECK(object) gt_fatal_check((object)==0,ZERO,((char*)GT_QUOTE(object)))
#else
  #define GT_NULL_CHECK(object)
  #define GT_ZERO_CHECK(object)
#endif

// Memory management

#define GT_ERROR_MEM_ALLOC "Could not allocate memory (%"PRIu64" requested)"
#define GT_ERROR_MEM_CALLOC "Could not allocate memory (%"PRIu64"x%"PRIu64" requested)"

GT_INLINE void* gt_malloc_(size_t const num_elements,const size_t element_size,
                           const bool init_mem,const int init_value) {
  // Request memory
  const size_t total_memory = num_elements*element_size;
  void* allocated_mem;
  if (gt_expect_false(init_mem && init_value==0)) {
    allocated_mem = calloc(num_elements,element_size);
    gt_cond_fatal_error(!allocated_mem,MEM_CALLOC,(uint64_t)num_elements,(uint64_t)element_size);
  } else {
    allocated_mem = malloc(total_memory);
    gt_cond_fatal_error(!allocated_mem,MEM_ALLOC,(uint64_t)total_memory);
  }
  if (gt_expect_false(init_mem && init_value!=0))
    memset(allocated_mem,init_value,total_memory);
  return allocated_mem;
}

#define gt_alloc(type) ((type*)gt_malloc_(1,sizeof(type),false,0))
#define gt_malloc(num_bytes) (gt_malloc_(1,num_bytes,false,0))
#define gt_calloc(num_elements,type,clear_mem) ((type*)gt_malloc_(num_elements,sizeof(type),clear_mem,0))

GT_INLINE void gt_free(void* mem_addr) {
  free(mem_addr);
  return;
}

// Vectors

#define GT_VECTOR_OK 0
#define GT_VECTOR_FAIL 1

typedef struct {
  void* memory;
  size_t used;
  size_t element_size;
  size_t elements_allocated;
} gt_vector;

#define GT_VECTOR_CHECK(vector) \
  GT_NULL_CHECK(vector); \
  GT_NULL_CHECK((vector)->memory); \
  GT_ZERO_CHECK((vector)->element_size)
#define GT_VECTOR_EXPAND_FACTOR (1.5)
#define gt_vector_get_mem(vector,type) ((type*)((vector)->memory))

GT_INLINE gt_vector* gt_vector_new(const size_t num_initial_elements,const size_t element_size) {
  GT_ZERO_CHECK(element_size);
  gt_vector* vector=gt_alloc(gt_vector);
  vector->element_size=element_size;
  vector->elements_allocated=num_initial_elements;
  vector->memory=gt_malloc(num_initial_elements*element_size);
  vector->used=0;
  return vector;
}
GT_INLINE gt_status gt_vector_reserve(gt_vector* const vector,const size_t num_elements,const bool zero_mem) {
  GT_VECTOR_CHECK(vector);
  if (vector->elements_allocated < num_elements) {
    size_t proposed=(float)vector->elements_allocated*GT_VECTOR_EXPAND_FACTOR;
    vector->elements_allocated=num_elements>proposed?num_elements:proposed;
    vector->memory=realloc(vector->memory,vector->elements_allocated*vector->element_size);
    if (!vector->memory)
      return GT_VECTOR_FAIL;
  }
  if (gt_expect_false(zero_mem))
    memset(vector->memory+vector->used*vector->element_size,0,
           (vector->elements_allocated-vector->used)*vector->element_size);
  return GT_VECTOR_OK;
}
GT_INLINE void gt_vector_delete(gt_vector* const vector) {
  GT_VECTOR_CHECK(vector);
  gt_free(vector->memory);
  gt_free(vector);
  return;
}

// Search pattern

typedef struct {
  uint8_t* peq; // Pattern equalities (Bit vector for Myers-DP)
  uint64_t pattern_length;    // Length
  uint64_t pattern_num_words; // ceil(Length / |w|)
  uint64_t pattern_mod;       // Length % |w|
  uint64_t peq_length;        // ceil(Length / |w|) * |w|
  // Auxiliary data
  uint8_t* P;
  uint8_t* M;
  uint8_t* level_mask;
  int64_t* score;
  int64_t* init_score;
  // Auxiliary buffer
  gt_vector* internal_buffer;
} gt_bpm_pattern;

#define GT_CDNA_ENC_CHAR_A 0
#define GT_CDNA_ENC_CHAR_C 1
#define GT_CDNA_ENC_CHAR_G 2
#define GT_CDNA_ENC_CHAR_T 3
#define GT_CDNA_ENC_CHAR_N 4

const uint8_t gt_cdna_encode[256] = {
  [0 ... 255] = GT_CDNA_ENC_CHAR_N,
  ['A'] = GT_CDNA_ENC_CHAR_A, ['C'] = GT_CDNA_ENC_CHAR_C, ['G'] = GT_CDNA_ENC_CHAR_G, ['T'] = GT_CDNA_ENC_CHAR_T,
  ['a'] = GT_CDNA_ENC_CHAR_A, ['c'] = GT_CDNA_ENC_CHAR_C, ['g'] = GT_CDNA_ENC_CHAR_G, ['t'] = GT_CDNA_ENC_CHAR_T
};

#define gt_cdna_encode(character) gt_cdna_encode[(uint8_t)character]

#define GT_DNA_RANGE 5
#define GT_BPM_INITIAL_BUFFER_SIZE ((16*GT_DNA_RANGE+16*5)*64)
#define GT_BPM_W8_LENGTH 8
#define GT_BPM_W8_MASK (1<<7)
#define GT_BPM_PEQ_IDX(encoded_character,block_id,num_blocks) ((encoded_character)*(num_blocks)+(block_id))

GT_INLINE gt_bpm_pattern* gt_bpm_pattern_new() {
  gt_bpm_pattern* const bpm_pattern = gt_alloc(gt_bpm_pattern);
  // Peq
  bpm_pattern->peq = NULL;
  // Auxiliary data
  bpm_pattern->P = NULL;
  bpm_pattern->M = NULL;
  bpm_pattern->level_mask = NULL;
  bpm_pattern->score = NULL;
  bpm_pattern->init_score = NULL;
  // Auxiliary buffer // TODO: Replace with slabs
  bpm_pattern->internal_buffer=gt_vector_new(GT_BPM_INITIAL_BUFFER_SIZE,1);
  // Return
  return bpm_pattern;
}
GT_INLINE void gt_bpm_pattern_delete(gt_bpm_pattern* const bpm_pattern) {
  gt_vector_delete(bpm_pattern->internal_buffer);
  gt_free(bpm_pattern);
  return;
}
GT_INLINE void gt_bpm_pattern_compile(
    gt_bpm_pattern* const bpm_pattern,const char* const pattern) {
  GT_NULL_CHECK(bpm_pattern);
  GT_NULL_CHECK(pattern);
  const uint64_t pattern_length = strlen(pattern);
  GT_ZERO_CHECK(pattern_length);
  const uint64_t word_size = sizeof(uint64_t);
  // Calculate dimensions
  const uint64_t word_length = word_size*GT_BPM_W8_LENGTH;
  const uint64_t pattern_num_words = (pattern_length+(word_length-1))/word_length;
  const uint64_t peq_length = pattern_num_words*word_length;
  const uint64_t pattern_mod = pattern_length%word_length;
  // Init fields
  bpm_pattern->pattern_length = pattern_length;
  bpm_pattern->pattern_num_words = pattern_num_words;
  bpm_pattern->pattern_mod = pattern_mod;
  bpm_pattern->peq_length = peq_length;
  // Allocate memory
  const uint64_t peq_size = GT_DNA_RANGE*pattern_num_words*word_size;
  const uint64_t aux_vector_size = pattern_num_words*word_size;
  const uint64_t score_size = pattern_num_words*8;
  gt_vector_reserve(bpm_pattern->internal_buffer,peq_size+3*aux_vector_size+2*score_size,false);
  bpm_pattern->peq = gt_vector_get_mem(bpm_pattern->internal_buffer,void);
  bpm_pattern->P = bpm_pattern->peq + peq_size;
  bpm_pattern->M = bpm_pattern->P + aux_vector_size;
  bpm_pattern->level_mask = bpm_pattern->M + aux_vector_size;
  bpm_pattern->score = (int64_t*) (bpm_pattern->level_mask + aux_vector_size);
  bpm_pattern->init_score = bpm_pattern->score + pattern_num_words;
  // Init peq
  memset(bpm_pattern->peq,0,peq_size);
  uint64_t i;
  for (i=0;i<pattern_length;++i) {
    const uint8_t enc_char = gt_cdna_encode(pattern[i]);
    const uint64_t block = i/GT_BPM_W8_LENGTH;
    const uint8_t mask = 1<<(i%GT_BPM_W8_LENGTH);
    bpm_pattern->peq[GT_BPM_PEQ_IDX(enc_char,block,pattern_num_words*word_size)] |= mask;
  }
  for (;i<peq_length;++i) {
    const uint64_t block = i/GT_BPM_W8_LENGTH;
    const uint8_t mask = 1<<(i%GT_BPM_W8_LENGTH);
    uint64_t j;
    for (j=0;j<GT_DNA_RANGE;++j) {
      bpm_pattern->peq[GT_BPM_PEQ_IDX(j,block,pattern_num_words*word_size)] |= mask;
    }
  }
  // Init auxiliary data
  const uint64_t top = pattern_num_words-1;
  memset(bpm_pattern->level_mask,0,aux_vector_size);
  for (i=0;i<top;++i) {
    bpm_pattern->level_mask[i*word_size+(word_size-1)] = GT_BPM_W8_MASK;
    bpm_pattern->init_score[i] = (int64_t)word_length;
  }
  if (pattern_mod>0) {
    const uint64_t mask_shift = pattern_mod-1;
    const uint64_t block = mask_shift/GT_BPM_W8_LENGTH;
    const uint8_t mask = 1<<(mask_shift%GT_BPM_W8_LENGTH);
    bpm_pattern->level_mask[top*word_size+block] = mask;
    bpm_pattern->init_score[top] = (int64_t)pattern_mod;
  } else {
    bpm_pattern->level_mask[top*word_size+(word_size-1)] = GT_BPM_W8_MASK;
    bpm_pattern->init_score[top] = (int64_t)word_length;
  }
  return;
}

// Myers' algorithm

#define GT_MAP_BLOCK_BPM_ADVANCE_BLOCK(Eq,mask,Pv,Mv,PHin,MHin,PHout,MHout) \
  /* Computes modulator vector {Xv,Xh} ( cases A&C ) */ \
  const uint64_t Xv = (Eq) | (Mv); \
  const uint64_t _Eq = (Eq) | (MHin); \
  const uint64_t Xh = (((_Eq & (Pv)) + (Pv)) ^ (Pv)) | (_Eq); \
  /* Calculate Hout */ \
  uint64_t Ph = (Mv) | ~((Xh) | (Pv)); \
  uint64_t Mh = (Pv) & (Xh); \
  /* Account Hout that propagates for the next block */ \
  (PHout) = (Ph & (mask))!=0; \
  (MHout) = (Mh & (mask))!=0; \
  /* Hout become the Hin of the next cell */ \
  Ph <<= 1; \
  Mh <<= 1; \
  /* Account Hin coming from the previous block */ \
  Ph |= (PHin); \
  Mh |= (MHin); \
  /* Finally, generate the Vout */ \
  (Pv) = Mh | ~(Xv | Ph); \
  (Mv) = Ph & Xv

GT_INLINE bool gt_bpm_get_distance(
    const gt_bpm_pattern* const bpm_pattern,const char* const sequence,
    int64_t* const distance,int64_t* const position) {
  // Pattern variables
  const uint64_t* peq = (uint64_t*)bpm_pattern->peq;
  const uint64_t num_words = bpm_pattern->pattern_num_words;
  uint64_t* const P = (uint64_t*)bpm_pattern->P;
  uint64_t* const M = (uint64_t*)bpm_pattern->M;
  const uint64_t* const level_mask = (uint64_t*)bpm_pattern->level_mask;
  int64_t* const score = (int64_t*)bpm_pattern->score;
  const int64_t* const init_score = (int64_t*)bpm_pattern->init_score;
  // Initialize search
  const uint64_t word_ones = ((uint64_t)0) - ((uint64_t)1);
  uint64_t min_score = UINT64_MAX, min_score_position = UINT64_MAX;
  uint64_t i;
  P[0]=word_ones;
  M[0]=0;
  score[0] = init_score[0];
  for (i=1;i<num_words;++i) {
    P[i]=word_ones;
    M[i]=0;
    score[i] = score[i-1] + init_score[i];
  }
  // Advance in DP-bit_encoded matrix
  uint64_t sequence_position;
  for (sequence_position=0;sequence[sequence_position]!='\0';++sequence_position) {
    // Fetch next character
    const uint8_t enc_char = gt_cdna_encode(sequence[sequence_position]);
    // Advance all blocks
    uint64_t PHin=0,MHin=0,PHout,MHout;
    for (i=0;i<num_words;++i) {
      uint64_t Pv = P[i];
      uint64_t Mv = M[i];
      const uint64_t mask = level_mask[i];
      const uint64_t Eq = peq[GT_BPM_PEQ_IDX(enc_char,i,num_words)];
      /* Compute Block */
      GT_MAP_BLOCK_BPM_ADVANCE_BLOCK(Eq,mask,Pv,Mv,PHin,MHin,PHout,MHout);
      /* Save Block Pv,Mv */
      P[i]=Pv;
      M[i]=Mv;
      /* Adjust score and swap propagate Hv */
      score[i] += (int64_t)(PHout-MHout);
      PHin=PHout;
      MHin=MHout;
    }
    // Check match
    if (score[num_words-1] < min_score) {
      min_score_position = sequence_position;
      min_score = score[num_words-1];
    }
  }
  // Return results
  if (min_score!=UINT64_MAX) {
    *distance = (int64_t)min_score;
    *position = (int64_t)min_score_position;
    return true;
  } else {
    *distance = -1;
    *position = -1;
    return false;
  }
}
GT_INLINE bool gt_bpm_get_distance_bounded(
    const gt_bpm_pattern* const bpm_pattern,const char* const sequence,const uint64_t max_distance,
    int64_t* const distance,int64_t* const position) {
  // Pattern variables
  const uint64_t num_words = bpm_pattern->pattern_num_words;
  const uint64_t max_distance__1 = max_distance+1;
  const uint64_t* peq = (uint64_t*)bpm_pattern->peq;
  uint64_t* const P = (uint64_t*)bpm_pattern->P;
  uint64_t* const M = (uint64_t*)bpm_pattern->M;
  const uint64_t* const level_mask = (uint64_t*)bpm_pattern->level_mask;
  int64_t* const score = (int64_t*)bpm_pattern->score;
  const int64_t* const init_score = (int64_t*)bpm_pattern->init_score;
  // Initialize search
  const uint64_t word_ones = ((uint64_t)0) - ((uint64_t)1);
  const uint64_t word_length = sizeof(uint64_t)*8;
  const uint64_t top = num_words-1;
  uint64_t top_level = (max_distance>0) ? (max_distance+(word_length-1))/word_length : 1;
  // A bound wider than the pattern is long asks for more blocks than the pattern has, and
  // those lie past the end of its vectors: the pattern's own are all there is to work on
  if (top_level>num_words) top_level = num_words;
  uint64_t min_score = UINT64_MAX, min_score_position = UINT64_MAX;
  // Reset score,P,M
  uint64_t i;
  P[0]=word_ones;
  M[0]=0;
  score[0] = init_score[0];
  for (i=1;i<top_level;++i) {
    P[i]=word_ones;
    M[i]=0;
    score[i] = score[i-1] + init_score[i];
  }
  // Advance in DP-bit_encoded matrix
  uint64_t sequence_position;
  for (sequence_position=0;sequence[sequence_position]!='\0';++sequence_position) {
    // Fetch next character
    const uint8_t enc_char = gt_cdna_encode(sequence[sequence_position]);
    // Advance all blocks
    uint64_t i;
    uint64_t PHin=0,MHin=0,PHout,MHout;
    for (i=0;i<top_level;++i) {
      uint64_t Pv = P[i];
      uint64_t Mv = M[i];
      const uint64_t mask = level_mask[i];
      const uint64_t Peq = peq[GT_BPM_PEQ_IDX(enc_char,i,num_words)];
      /* Compute Block */
      GT_MAP_BLOCK_BPM_ADVANCE_BLOCK(Peq,mask,Pv,Mv,PHin,MHin,PHout,MHout);
      /* Save Block Pv,Mv */
      P[i]=Pv;
      M[i]=Mv;
      /* Adjust score and swap propagate Hv */
      score[i] += (int64_t)(PHout-MHout);
      PHin=PHout;
      MHin=MHout;
    }
    // Cut-off
    const uint64_t last = top_level-1;
    if (gt_expect_false(score[last]<=max_distance__1)) {
      const uint64_t last_score = score[last]+(MHin-PHin);
      const uint64_t Peq=peq[GT_BPM_PEQ_IDX(enc_char,top_level,num_words)];
      if (last_score<=max_distance && last<top && (MHin || (Peq & 1))) {
        // Init block V
        uint64_t Pv = word_ones;
        uint64_t Mv = 0;
        const uint64_t mask = level_mask[top_level];
        /* Compute Block */
        GT_MAP_BLOCK_BPM_ADVANCE_BLOCK(Peq,mask,Pv,Mv,PHin,MHin,PHout,MHout);
        /* Save Block Pv,Mv */
        P[top_level]=Pv;
        M[top_level]=Mv;
        /* Set score & increment the top level block */
        score[top_level] = last_score + init_score[top_level] + (PHout-MHout);
        ++top_level;
      } else {
        while (score[top_level-1] > (max_distance+init_score[top_level-1])) {
          --top_level;
        }
      }
    } else {
      while (score[top_level-1] > (max_distance+init_score[top_level-1])) {
        --top_level;
      }
    }
    // Check match
    if (top_level==num_words && score[top_level-1]<=max_distance) {
      if (score[top_level-1]<min_score)  {
        min_score_position = sequence_position;
        min_score = score[top_level-1];
      }
    }
  }
  // Return results
  if (min_score!=UINT64_MAX) {
    *distance = (int64_t)min_score;
    *position = (int64_t)min_score_position;
    return true;
  } else {
    *distance = -1;
    *position = -1;
    return false;
  }
}

#define MINIMUM_NUM_SEQUENCES 10000

void gt_bpm_get_distances(
    const char* const pattern,const char** const sequences,const size_t num_sequences,
    uint64_t num_threads,
    int64_t* const distances,int64_t* const positions) {
#ifdef _OPENMP
  omp_set_num_threads(num_sequences>=MINIMUM_NUM_SEQUENCES?num_threads:1);
#endif
  // Allocate and compile pattern.
  // Unfortunately, we need to have one per thread due to the sneaky internal buffer
  gt_bpm_pattern **patterns=calloc(num_threads, sizeof(gt_bpm_pattern*));
#pragma omp parallel for default(none) shared(num_threads, patterns, pattern)
  for(size_t t=0;t<num_threads;++t) {
    patterns[t]=gt_bpm_pattern_new();
    gt_bpm_pattern_compile(patterns[t],pattern);
  }
  // Compute distances
  size_t sequences_per_thread=1+(num_sequences-1)/num_threads;
#pragma omp parallel for default(none) shared(num_threads, sequences_per_thread, num_sequences, patterns, sequences, distances, positions)
  for (size_t t=0;t<num_threads;++t) {
    const size_t start=t*sequences_per_thread;
    const size_t cond=start+sequences_per_thread;
    const size_t end=(cond<num_sequences?cond:num_sequences);
    for (size_t sequence_i=start;sequence_i<end;++sequence_i) {
      gt_bpm_get_distance(patterns[t],sequences[sequence_i],
                          distances+sequence_i,positions+sequence_i);
    }
  }
#pragma omp parallel for default(none) shared(num_threads, patterns)
  for(size_t t=0;t<num_threads;++t) {
    gt_bpm_pattern_delete(patterns[t]);
  }
  free(patterns);
  return;
}

/*
void gt_bpm_get_distances_bounded(
    const char* const pattern,const char** const sequences,const size_t num_sequences,
    const uint64_t _max_distance,const uint64_t num_threads,
    int64_t* const distances,int64_t* const positions) {
#ifdef _OPENMP
  omp_set_num_threads(num_sequences>=MINIMUM_NUM_SEQUENCES?num_threads:1);
#endif
  const uint64_t max_distance=(_max_distance==-1?63:_max_distance);
  // Allocate and compile pattern.
  // Unfortunately, we need to have one per thread due to the sneaky internal buffer
  gt_bpm_pattern **patterns=calloc(num_threads, sizeof(gt_bpm_pattern*));
#pragma omp parallel for default(none) shared(num_threads, patterns, pattern)
  for(size_t t=0;t<num_threads;++t) {
    patterns[t]=gt_bpm_pattern_new();
    gt_bpm_pattern_compile(patterns[t],pattern);
  }
  // Compute distances
  size_t sequences_per_thread=1+(num_sequences-1)/num_threads;
#pragma omp parallel for default(none) shared(num_threads, sequences_per_thread, num_sequences, patterns, sequences, max_distance, distances, positions)
  for (size_t t=0;t<num_threads;++t) {
    const size_t start=t*sequences_per_thread;
    const size_t cond=start+sequences_per_thread;
    const size_t end=(cond<num_sequences?cond:num_sequences);
    for (size_t sequence_i=start;sequence_i<end;++sequence_i) {
      gt_bpm_get_distance_bounded(patterns[t],sequences[sequence_i],1+max_distance,
                                  distances+sequence_i,positions+sequence_i);
    }
  }
#pragma omp parallel for default(none) shared(num_threads, patterns)
  for(size_t t=0;t<num_threads;++t) {
    gt_bpm_pattern_delete(patterns[t]);
  }
  free(patterns);
  return;
}
*/

void gt_bpm_get_distances_bounded(
    const char* const pattern,const char** const sequences,const size_t num_sequences,
    const uint64_t _max_distance,const uint64_t _max_additional_strata,const uint64_t num_threads,
    int64_t* const distances,int64_t* const positions) {
#ifdef _OPENMP
  omp_set_num_threads(num_sequences>=MINIMUM_NUM_SEQUENCES?num_threads:1);
#endif
  // No distance is larger than the pattern is long, which is therefore what no bound means
  // and the most that a bound can ask for; and every stratum is as many as there are distances
  const uint64_t pattern_length=strlen(pattern);
  const uint64_t max_distance=
    (_max_distance==(uint64_t)-1||_max_distance>pattern_length)?pattern_length:_max_distance;
  const uint64_t max_additional_strata=
    (_max_additional_strata==(uint64_t)-1||_max_additional_strata>max_distance)?
      max_distance:_max_additional_strata;
  // Allocate and compile pattern
  gt_bpm_pattern **patterns=calloc(num_threads, sizeof(gt_bpm_pattern*));
#pragma omp parallel for default(none) shared(num_threads, patterns, pattern)
  for(size_t t=0;t<num_threads;++t) {
    patterns[t]=gt_bpm_pattern_new();
    gt_bpm_pattern_compile(patterns[t],pattern);
  }
  // Which distances have been met so far, from 0 to the largest that may be
  int* const hits=calloc(max_distance+2,sizeof(int));
  // Compute distances
  size_t sequences_per_thread=1+(num_sequences-1)/num_threads;
#pragma omp parallel for default(none) shared(num_threads, sequences_per_thread, num_sequences, patterns, sequences, max_distance, max_additional_strata, hits, distances, positions)
  for (size_t t=0;t<num_threads;++t) {
    const size_t start=t*sequences_per_thread;
    const size_t cond=start+sequences_per_thread;
    const size_t end=(cond<num_sequences?cond:num_sequences);
    for (size_t sequence_i=start;sequence_i<end;++sequence_i) {
      size_t strata=1+max_additional_strata, i;
      for (i=0;i<=max_distance;++i) {
        if (hits[i]>0)
          --strata;
        if (strata==0)
          break;
      }
      gt_bpm_get_distance_bounded(patterns[t],sequences[sequence_i],1+i,
                                  distances+sequence_i,positions+sequence_i);
      const int64_t distance=distances[sequence_i];
      if (distance>-1&&(uint64_t)distance<=max_distance&&hits[distance]==0)
        hits[distance]=1;
    }
  }
  // Set to -1 all distances above bounds
  size_t strata=1+max_additional_strata, i;
  for (i=0;i<=max_distance;++i) {
    if (hits[i]>0)
      --strata;
    if (strata==0)
      break;
  }
  for (size_t sequence_i=0;sequence_i<num_sequences;++sequence_i) {
    const int64_t distance=distances[sequence_i];
    if (distance>max_distance||distance>i)
      distances[sequence_i]=-1;
  }
#pragma omp parallel for default(none) shared(num_threads, patterns)
  for(size_t t=0;t<num_threads;++t) {
    gt_bpm_pattern_delete(patterns[t]);
  }
  free(patterns);
  free(hits);
  return;
}

