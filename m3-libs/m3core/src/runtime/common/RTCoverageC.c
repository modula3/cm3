/* Copyright (C) 2026 The Critical Mass Modula-3 project.   */
/* See the file COPYRIGHT for a full description.          */

/* Writing the coverage database (RTCoverage).  Each table a unit compiled
   with -Z registers is appended as the record analyze_coverage reads: a
   C long holding the length of the table's contents, then the contents,
   which lie between the markers "<<<<Coverage 1.0" and "Coverage 1.0>>>>". */

#ifndef INCLUDED_M3CORE_H
#include "m3core.h"
#endif

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifdef __cplusplus
extern "C" {
#endif

/* Broken in two, so that the markers occur only in the tables. */
static const char marker[] = "Coverage 1.0";
static FILE* database;

BOOLEAN __cdecl RTCoverage__Begin(void)
{
  const char* name = getenv("COVERAGE_DATABASE");
  if (name == NULL || name[0] == 0) name = "coverage.out";
  database = fopen(name, "ab");
  if (database == NULL) {
    /* fputs, not fprintf: m3core.dll links no inline-stdio library (MSVC) */
    fputs("coverage: cannot report coverage to ", stderr);
    fputs(name, stderr);
    fputs("\n", stderr);
  }
  return database != NULL;
}

void __cdecl RTCoverage__Table(const char* t)
{
  size_t const m = sizeof(marker) - 1;
  const char* start;
  const char* c;
  long len;

  if (database == NULL || t == NULL) return;
  if (memcmp(t, "<<<<", 4) != 0 || memcmp(t + 4, marker, m) != 0) return;
  start = t + 4 + m;
  /* The contents are padded to whole integers, and the trailer follows
     them; no count or name inside contains the marker. */
  for (c = start; ; c++) {
    if (c[0] == 'C' && memcmp(c, marker, m) == 0 && memcmp(c + m, ">>>>", 4) == 0)
      break;
  }
  len = (long)(c - start);
  fwrite(&len, sizeof(len), 1, database);
  fwrite(start, 1, (size_t)len, database);
}

void __cdecl RTCoverage__End(void)
{
  if (database != NULL) fclose(database);
  database = NULL;
}

#ifdef __cplusplus
} /* extern "C" */
#endif
