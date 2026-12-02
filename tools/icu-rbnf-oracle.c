/* icu-rbnf-oracle — ICU's spelling of integers by a named CLDR rule set,
   the oracle tools/icu-rbnf-differential.sh holds src/fn/rbnf.lisp to.

     icu-rbnf-oracle LOCALE %RULE-SET FROM TO   one line per n in FROM..TO
     icu-rbnf-oracle LOCALE %RULE-SET -         the numbers from stdin
     icu-rbnf-oracle --cldr-version             the CLDR version ICU carries

   Each output line is "n<TAB>spelling" in UTF-8, or "n<TAB>#ERROR code".
   Built by the .sh against Homebrew's icu4c@78 (CLDR 48, the release
   vendored in data/cldr/); another ICU works if its CLDR version matches
   the data, which --cldr-version lets the script check first. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unicode/unum.h>
#include <unicode/ulocdata.h>
#include <unicode/ustring.h>

static void spell(UNumberFormat *f, long long n) {
  UChar buf[1024];
  char out[4096];
  UErrorCode st = U_ZERO_ERROR;
  int32_t len = unum_formatInt64(f, n, buf, 1024, NULL, &st);
  if (U_FAILURE(st)) { printf("%lld\t#ERROR %s\n", n, u_errorName(st)); return; }
  st = U_ZERO_ERROR;
  u_strToUTF8(out, sizeof out, NULL, buf, len, &st);
  printf("%lld\t%s\n", n, out);
}

int main(int argc, char **argv) {
  if (argc == 2 && strcmp(argv[1], "--cldr-version") == 0) {
    UVersionInfo v; char s[U_MAX_VERSION_STRING_LENGTH];
    UErrorCode st = U_ZERO_ERROR;
    ulocdata_getCLDRVersion(v, &st);
    if (U_FAILURE(st)) { fprintf(stderr, "cldr version: %s\n", u_errorName(st)); return 1; }
    u_versionToString(v, s);
    printf("%s\n", s);
    return 0;
  }
  /* --symbols LOCALE...: per locale, the two number symbols a rule's
     decimal pattern (=#,##0=) is written with — the grouping separator
     and the ten digits of the locale's default numbering system — as
     "locale<TAB>separator<TAB>digits" in UTF-8. ICU resolves CLDR's
     inheritance (parent locales, numbering systems) itself; this is how
     tools/cldr-number-symbols.sh builds data/cldr/number-symbols.xml. */
  if (argc >= 2 && strcmp(argv[1], "--symbols") == 0) {
    static const UNumberFormatSymbol digit_syms[10] = {
      UNUM_ZERO_DIGIT_SYMBOL, UNUM_ONE_DIGIT_SYMBOL, UNUM_TWO_DIGIT_SYMBOL,
      UNUM_THREE_DIGIT_SYMBOL, UNUM_FOUR_DIGIT_SYMBOL, UNUM_FIVE_DIGIT_SYMBOL,
      UNUM_SIX_DIGIT_SYMBOL, UNUM_SEVEN_DIGIT_SYMBOL, UNUM_EIGHT_DIGIT_SYMBOL,
      UNUM_NINE_DIGIT_SYMBOL };
    for (int i = 2; i < argc; i++) {
      UErrorCode st = U_ZERO_ERROR;
      UNumberFormat *f = unum_open(UNUM_DECIMAL, NULL, 0, argv[i], NULL, &st);
      if (U_FAILURE(st)) { fprintf(stderr, "%s: %s\n", argv[i], u_errorName(st)); return 1; }
      UChar sym[64]; char out[256]; int32_t len;
      st = U_ZERO_ERROR;
      len = unum_getSymbol(f, UNUM_GROUPING_SEPARATOR_SYMBOL, sym, 64, &st);
      u_strToUTF8(out, sizeof out, NULL, sym, len, &st);
      printf("%s\t%s\t", argv[i], out);
      for (int d = 0; d < 10; d++) {
        st = U_ZERO_ERROR;
        len = unum_getSymbol(f, digit_syms[d], sym, 64, &st);
        u_strToUTF8(out, sizeof out, NULL, sym, len, &st);
        printf("%s", out);
      }
      printf("\n");
      unum_close(f);
    }
    return 0;
  }
  if (argc < 4) {
    fprintf(stderr, "usage: %s LOCALE %%RULE-SET FROM TO | LOCALE %%RULE-SET - | --cldr-version\n", argv[0]);
    return 2;
  }
  /* A rule set lives in one of three CLDR groupings, and ICU opens each
     as its own formatter style: try SpelloutRules, then OrdinalRules,
     then NumberingSystemRules, and keep the first that accepts the name.
     (The first version opened SPELLOUT only, and every OrdinalRules set
     read as a total mismatch.) */
  UNumberFormatStyle styles[] = { UNUM_SPELLOUT, UNUM_ORDINAL, UNUM_NUMBERING_SYSTEM };
  UChar rs[256];
  u_uastrcpy(rs, argv[2]);
  UNumberFormat *f = NULL;
  for (int k = 0; k < 3 && f == NULL; k++) {
    UErrorCode st = U_ZERO_ERROR;
    f = unum_open(styles[k], NULL, 0, argv[1], NULL, &st);
    if (U_FAILURE(st)) { f = NULL; continue; }
    unum_setTextAttribute(f, UNUM_DEFAULT_RULESET, rs, -1, &st);
    if (U_FAILURE(st)) { unum_close(f); f = NULL; }
  }
  if (f == NULL) { fprintf(stderr, "%s %s: no formatter accepts it\n", argv[1], argv[2]); return 1; }
  if (strcmp(argv[3], "-") == 0) {
    long long n;
    while (scanf("%lld", &n) == 1) spell(f, n);
  } else {
    if (argc != 5) { fprintf(stderr, "FROM needs a TO\n"); return 2; }
    for (long long n = atoll(argv[3]), to = atoll(argv[4]); n <= to; n++) spell(f, n);
  }
  unum_close(f);
  return 0;
}
