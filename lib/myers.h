/*
  myers.h -- (c) 2023      Paolo Ribeca, <paolo.ribeca@gmail.com>
             (c) 2012-2017 Santiago Marco-Sola <santiagomsola@gmail.com>
                           et al.

  myers.h implements Myers' bit-parallel algorithm to compute the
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

#ifndef MYERS_H
#define MYERS_H

#include <stddef.h>
#include <stdint.h>
#include <stdbool.h>

// Enable this if you want some consistency checks to be skipped
//#define GT_NO_CONSISTENCY_CHECKS

// All the input strings _must_ be '\0'-terminated.
// The functions do _not_ allocate, i.e. positions and distances must have been allocated elsewhere
// If no match is found with the specified parameters, distance and position are set to -1

void gt_bpm_get_distances(
    const char* const pattern,const char** const sequences,const size_t num_sequences,
    const uint64_t num_threads,
    int64_t* const distances,int64_t* const positions
);
void gt_bpm_get_distances_bounded(
    const char* const pattern,const char** const sequences,const size_t num_sequences,
    const uint64_t max_distance,const uint64_t max_additional_strata,const uint64_t num_threads,
    int64_t* const distances,int64_t* const positions
);

#endif // MYERS_H
