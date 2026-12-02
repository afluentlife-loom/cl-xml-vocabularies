/* icu-rules.c — print a locale's collation TAILORING RULES as ICU holds
   them: ucol_getRules, the LDML rule string ICU builds from CLDR's
   collation/<locale>.xml (UTS #35 Part 5). Writes the rules to stdout and
   a provenance line to stderr. Used by tools/collation-rules/extract.sh. */
#include <stdio.h>
#include <unicode/ucol.h>
#include <unicode/ustring.h>
#include <unicode/uversion.h>
int main(int argc, char **argv) {
  if (argc != 2) { fprintf(stderr, "usage: icu-rules LOCALE\n"); return 2; }
  UErrorCode e = U_ZERO_ERROR;
  UCollator *c = ucol_open(argv[1], &e);
  if (U_FAILURE(e)) { fprintf(stderr, "ucol_open %s: %s\n", argv[1], u_errorName(e)); return 1; }
  int32_t n; const UChar *r = ucol_getRules(c, &n);
  static char buf[1 << 20];
  u_strToUTF8(buf, sizeof buf, NULL, r, n, &e);
  if (U_FAILURE(e)) { fprintf(stderr, "u_strToUTF8: %s\n", u_errorName(e)); return 1; }
  UVersionInfo iv, uv; char is[U_MAX_VERSION_STRING_LENGTH], us[U_MAX_VERSION_STRING_LENGTH];
  u_getVersion(iv); u_versionToString(iv, is);
  u_getUnicodeVersion(uv); u_versionToString(uv, us);
  const char *actual = ucol_getLocaleByType(c, ULOC_ACTUAL_LOCALE, &e);
  fprintf(stderr, "ICU %s; Unicode %s; requested %s; actual %s\n", is, us, argv[1], actual);
  printf("%s\n", buf);
  ucol_close(c);
  return 0;
}
