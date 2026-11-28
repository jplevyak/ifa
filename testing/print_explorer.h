// SPDX-License-Identifier: BSD-3-Clause
// Phase printer for the explorer's data as a value (ifa_explorer_data):
// what an embedder that records every IFA run gets back.

#ifndef PRINT_EXPLORER_H
#define PRINT_EXPLORER_H

#include <stdio.h>

class IF1;
void print_explorer_normalized(FILE *fp, IF1 *p);

#endif
