# tools/perf-opportunity-register.awk — the register's arithmetic and its
# text (internal record of 2026-11-29); run by tools/perf-opportunity-register.sh, which names
# each input with part=NAME before it. Every figure is computed here from
# the tables; nothing is carried over from a record's prose.

# a ratio at the clock's grain, as internal record of 2026-11-29's compare.py takes it: max(a, 0.1 ms) / max(b, 0.1 ms)
function ratio(a, b) { a += 0; b += 0; return (a > 0.1 ? a : 0.1) / (b > 0.1 ? b : 0.1) }
function pos(x) { return x > 0 ? x : 0 }
function num(x) { return x ~ /^-?[0-9]+(\.[0-9]+)?([eE]-?[0-9]+)?$/ }
function pct(x) { return sprintf("%5.1f%%", 100 * x) }
function frac(s) { if (s ~ /%$/) { sub(/%$/, "", s); return s / 100 } return s }
function addcase(c) { if (!(c in known)) { known[c] = 1; universe[++nu] = c } }

# the cases a term names, as names[c] = 1 (returns how many it added)
function resolve(term, names,    n, i, c, col, x, re, k, toks, m) {
  n = 0
  if (term == "-") return 0
  if (term ~ /^fixes:/) {
    split(substr(term, 7), k, ">="); col = k[1]; x = k[2] + 0
    for (i = 1; i <= nfix; i++) { c = fixname[i]
      if (fixv[c, col] != "-" && fixv[c, col] + 0 >= x) { names[c] = 1; n++ } }
    return n
  }
  if (term ~ /^table:/) {
    split(substr(term, 7), k, ">="); col = k[1]; x = k[2] + 0
    for (i = 1; i <= n621; i++) { c = name621[i]
      if (num(t621[c, col]) && t621[c, col] + 0 >= x) { names[c] = 1; n++ } }
    return n
  }
  if (term ~ /^class:/) {
    col = substr(term, 7)
    for (c in fixof) { m = split(fixof[c], toks, /[ +]+/)
      for (i = 1; i <= m; i++) if (toks[i] == col) { names[c] = 1; n++ } }
    return n
  }
  re = term; gsub(/[.]/, "[.]", re); gsub(/[*]/, ".*", re); re = "^" re "$"
  for (i = 1; i <= nu; i++) if (universe[i] ~ re) { names[universe[i]] = 1; n++ }
  return n
}

# a case's removable fraction by a row's MEASURED terms ("" when none says)
function measured(spec, c,    m, t, i, k, col, v, x, kv, j, mm) {
  m = split(spec, t, " ")
  for (i = 1; i <= m; i++) {
    if (t[i] == "-") return ""
    if (t[i] ~ /^fixed:/) {
      mm = split(substr(t[i], 7), kv, ",")
      for (j = 1; j <= mm; j++) { split(kv[j], k, "="); if (k[1] == c) return k[2] + 0 }
      continue
    }
    if (t[i] ~ /^fixes:/) { col = substr(t[i], 7)
      if ((c, col) in fixv && fixv[c, col] != "-") return fixv[c, col] + 0
      continue }
    if (t[i] ~ /^table:/) { split(substr(t[i], 7), k, ":"); v = t621[c, k[1]]
      if (!num(v)) continue
      x = v + 0
      if (k[2] == "excess") return x / (1 + x)
      return x }
  }
  return ""
}

# a pair's ratio list, largest first: fills ord[1..n] (insertion sort, ties by name)
function rank(num_col, den_col, ord,    n, i, j, c, r, t) {
  n = 0
  for (i = 1; i <= ncase; i++) { c = casename[i]
    if (verdict[c, num_col] == "success" && verdict[c, den_col] == "success" && ms[c, den_col] > 0) {
      r = ratio(ms[c, num_col], ms[c, den_col])
      j = ++n
      while (j > 1 && (rr[ord[j-1]] < r || (rr[ord[j-1]] == r && ord[j-1] > c))) { ord[j] = ord[j-1]; j-- }
      ord[j] = c; rr[c] = r
    } }
  return n
}

part == "src" { src[++nsrc] = $0; next }

part == "merged" && FNR == 1 { for (i = 1; i <= NF; i++) col[$i] = i; next }
part == "merged" {
  c = $1; if (c ~ /^plant-/) next
  casename[++ncase] = c; addcase(c)
  for (e in engines) {
    verdict[c, e] = $(col[e " verdict"]); ms[c, e] = $(col[e " ms"])
  }
  next
}

part == "cl" { clst[$1] = $0; next }
part == "sj" { sjst[$1] = $0; next }

part == "t621" && FNR == 1 { for (i = 1; i <= NF; i++) tcol[i] = $i; next }
part == "t621" {
  if (!num($3)) next
  c = $1; name621[++n621] = c; in621[c] = 1; addcase(c)
  for (i = 1; i <= NF; i++) t621[c, tcol[i]] = $i
  T621 += -log($3 + 0)
  next
}

part == "fixes" {
  m = split($0, f, /  +/)
  if (m < 6 || f[2] !~ /^[0-9]+$/) next
  c = f[1]; fixname[++nfix] = c; addcase(c)
  fixv[c, "removed"] = frac(f[4]); fixv[c, "memo"] = frac(f[5]); fixv[c, "text"] = frac(f[6])
  next
}

part == "classes" { if ($0 ~ /^#/ || NF < 4) next; fixof[$1] = $4; addcase($1); next }

part == "opp" {
  if ($0 ~ /^#/ || NF < 10) next
  k = ++nopp
  for (i = 1; i <= 10; i++) { v = $i; sub(/^ +/, "", v); sub(/ +$/, "", v); o[k, i] = v }
  next
}

BEGIN {
  engines["CL"]; engines["SaxonC-HE"]; engines["Saxon-HE/J"]; engines["route A"]
  CL = "CL"; SJ = "Saxon-HE/J"; RA = "route A"; SC = "SaxonC-HE"
}

END {
  # THE SHARED SET
  for (i = 1; i <= ncase; i++) { c = casename[i]
    if (verdict[c, CL] == "success" && verdict[c, SC] == "success" && verdict[c, SJ] == "success" && verdict[c, RA] == "success") {
      inset[c] = 1; nset++
      ncs[c] = log(ratio(ms[c, CL], ms[c, SJ])); Ncs += ncs[c]
      lcs[c] = pos(ncs[c]); las[c] = pos(log(ratio(ms[c, RA], ms[c, SJ]))); lca[c] = pos(log(ratio(ms[c, CL], ms[c, RA])))
      Tcs += lcs[c]; Tas += las[c]; Tca += lca[c]; Gas += log(ratio(ms[c, RA], ms[c, SJ])); Gca += log(ratio(ms[c, CL], ms[c, RA]))
      xcs[c] = ms[c, CL] - ms[c, SJ]; if (xcs[c] < 0) xcs[c] = 0; Xcs += xcs[c]
      xas[c] = ms[c, RA] - ms[c, SJ]; if (xas[c] < 0) xas[c] = 0; Xas += xas[c]
      Scl += ms[c, CL]; Ssj += ms[c, SJ]; Sra += ms[c, RA]
    } }

  for (i = 1; i <= ncase; i++) { c = casename[i]
    if (verdict[c, CL] == "success" && verdict[c, SJ] == "success") { pcs[c] = pos(log(ratio(ms[c, CL], ms[c, SJ]))); Pcs += pcs[c]; npcs++ }
    if (verdict[c, RA] == "success" && verdict[c, SJ] == "success") { pas[c] = pos(log(ratio(ms[c, RA], ms[c, SJ]))); Pas += pas[c]; npas++ } }

  print "plan-0652 — the performance opportunity register (decision 1098)"
  print "Regenerate: sh tools/perf-opportunity-register.sh generate [DIR] (DIR a plan-0644 re-run); pin: ... check."
  print "Rows: docs/investigations/plan-0652/opportunities.txt. Rules: plan-0652's record (preamble)."
  print ""
  print "== THE SOURCES (each table hashed against its declaration)"
  for (i = 1; i <= nsrc; i++) { split(src[i], s, "\t"); printf "  %-10s %-16s %s  %s\n", s[1], s[2], s[3], s[4] }
  print "  plan-0621  s2-fixes.txt, s1-classes.txt (committed text)"
  print ""
  print "== THE GAPS OVER THE SHARED SET (plan-0644: the cases CL, SaxonC-HE, Saxon-HE/J and route A all pass)"
  printf "  cases in the set: %d\n", nset
  print "  (geometric mean; the net log gap, the sum of ln(ratio); the behind log gap, that sum over the cases the engine is behind on)"
  printf "  CL / Saxon-HE/J       %.3fx  net %6.2f  behind %6.2f; summed %.0f ms against %.0f, excess %.0f ms\n", exp(Ncs / nset), Ncs, Tcs, Scl, Ssj, Xcs
  printf "  route A / Saxon-HE/J  %.3fx  net %6.2f  behind %6.2f; summed %.0f ms against %.0f, excess %.0f ms\n", exp(Gas / nset), Gas, Tas, Sra, Ssj, Xas
  printf "  CL / route A          %.3fx  net %6.2f  behind %6.2f\n", exp(Gca / nset), Gca, Tca
  printf "  pairwise, each pair's own agreed set: CL / Saxon-HE/J behind %.2f over %d cases; route A / Saxon-HE/J behind %.2f over %d\n", Pcs, npcs, Pas, npas
  printf "  plan-0621, route A / CL in transform instructions: %.3fx over its %d agreeing cases (log gap %.2f)\n", exp(-T621 / n621), n621, T621
  print ""

  # each row's cases and shares
  for (k = 1; k <= nopp; k++) {
    delete nm; nt = split(o[k, 7], terms, " "); unknown = ""
    for (j = 1; j <= nt; j++) {
      got = resolve(terms[j], nm)
      if (got == 0 && terms[j] != "-") unknown = unknown " " terms[j]
    }
    inl = ""; outl = ""; nin = 0; nout = 0; pc = 0; npc = 0; pa = 0; npa = 0; cs = 0; ncs_ = 0; as = 0; ca = 0; ex = 0; exa = 0; ms_ = 0; nms = 0
    for (i = 1; i <= nu; i++) { c = universe[i]; if (!(c in nm)) continue
      names_of[k, c] = 1
      if (c in inset) { inl = inl " " c; nin++; cs += lcs[c]; ncs_ += ncs[c]; as += las[c]; ca += lca[c]; ex += xcs[c]; exa += xas[c] }
      else { outl = outl " " c; nout++ }
      if (c in pcs) { pc += pcs[c]; npc++ }
      if (c in pas) { pa += pas[c]; npa++ }
      if (c in in621) { ff = measured(o[k, 9], c); if (ff != "" && ff < 1) { ms_ += -log(1 - ff); nms++ } }
    }
    rowpc[k] = pc / Pcs; rowpa[k] = pa / Pas; rownpc[k] = npc; rownpa[k] = npa; rowcs[k] = cs / Tcs; rownet[k] = ncs_ / Ncs; rowas[k] = as / Tas; rowca[k] = ca / Tca; rowex[k] = (Xcs > 0 ? ex / Xcs : 0); rowexa[k] = (Xas > 0 ? exa / Xas : 0)
    rowms[k] = (nms ? ms_ / T621 : -1); rownms[k] = nms; rownin[k] = nin; rownout[k] = nout
    rowin[k] = inl; rowout[k] = outl; rowunk[k] = unknown
  }

  print "== THE REGISTER, IN THE RECOMMENDED ORDER"
  print "  (ceiling: the share of each gap's behind log (the cases the engine is behind on) held by the row's cases in the set —"
  print "   what vanishes if they reach parity; net: the registered form, of CL / Saxon-HE/J's net log; excess: its share of the summed milliseconds over Saxon-HE/J; measured: plan-0621's removal by a prototype or"
  print "   a measured bound, as a share of the CL / route A instruction log gap; shares overlap where rows share cases)"
  for (k = 1; k <= nopp; k++) {
    print ""
    printf "  %2s. %s — %s — owner: %s — %s\n", o[k, 1], o[k, 2], o[k, 3], o[k, 4], o[k, 5]
    printf "      %s\n", o[k, 6]
    printf "      cases: %d in the shared set, %d outside it%s\n", rownin[k], rownout[k], (rowunk[k] != "" ? "; NAMING NO CASE:" rowunk[k] : "")
    if (rowin[k] != "") printf "        in the set:%s\n", rowin[k]
    if (rowout[k] != "") printf "        outside it:%s\n", rowout[k]
    printf "      ceiling: CL / Saxon-HE/J %s (net %s, excess %s); route A / Saxon-HE/J %s (excess %s); CL / route A %s\n", pct(rowcs[k]), pct(rownet[k]), pct(rowex[k]), pct(rowas[k]), pct(rowexa[k]), pct(rowca[k])
    printf "      behind log: CL / Saxon-HE/J %.3f, route A / Saxon-HE/J %.3f, CL / route A %.3f (the set's %.2f, %.2f, %.2f)\n", rowcs[k] * Tcs, rowas[k] * Tas, rowca[k] * Tca, Tcs, Tas, Tca
    printf "      pairwise: CL / Saxon-HE/J %s over %d of the row's cases; route A / Saxon-HE/J %s over %d\n", pct(rowpc[k]), rownpc[k], pct(rowpa[k]), rownpa[k]
    if (rowms[k] >= 0) printf "      measured: %s of CL / route A's instruction log gap, over %d of plan-0621's cases (%s)\n", pct(rowms[k]), rownms[k], o[k, 9]
    else printf "      measured: no record measured this fix's removal\n"
    printf "      technique: %s\n", o[k, 8]
    printf "      evidence: %s\n", o[k, 10]
  }
  print ""

  print "== THE ROWS BY CEILING SHARE OF CL / Saxon-HE/J (then route A / Saxon-HE/J)"
  for (k = 1; k <= nopp; k++) ordk[k] = k
  for (i = 2; i <= nopp; i++) { j = i; t = ordk[i]
    while (j > 1 && (rowcs[ordk[j-1]] < rowcs[t] || (rowcs[ordk[j-1]] == rowcs[t] && rowas[ordk[j-1]] < rowas[t]))) { ordk[j] = ordk[j-1]; j-- }
    ordk[j] = t }
  printf "  %-14s %-8s %9s %9s %9s %9s %9s %9s %10s  %s\n", "row", "engines", "CL/SJ", "net", "A/SJ", "CL/A", "CL/SJ p", "A/SJ p", "measured", "owner"
  top5 = 0; top5n = 0
  for (i = 1; i <= nopp; i++) { k = ordk[i]; if (i <= 5) { top5 += rowcs[k]; top5n += rownet[k] }
    printf "  %-14s %-8s %9s %9s %9s %9s %9s %9s %10s  %s\n", o[k, 2], o[k, 3], pct(rowcs[k]), pct(rownet[k]), pct(rowas[k]), pct(rowca[k]), pct(rowpc[k]), pct(rowpa[k]), (rowms[k] >= 0 ? pct(rowms[k]) : "-"), o[k, 4] }
  printf "  the five largest by CL / Saxon-HE/J: %s of its behind log, %s of its net log, summed (a case two rows name counted twice)\n", pct(top5), pct(top5n)
  u5 = 0; u5n = 0
  for (i = 1; i <= ncase; i++) { c = casename[i]; if (!(c in inset)) continue; hit = 0
    for (j = 1; j <= 5 && j <= nopp; j++) if ((ordk[j], c) in names_of) hit = 1
    if (hit) { u5 += lcs[c]; u5n += ncs[c] } }
  printf "  the same five rows' cases, each case once: %s of the behind log, %s of the net log\n", pct(u5 / Tcs), pct(u5n / Ncs)
  print ""

  print "== BY OWNER (the union of the rows' cases in the set, each case once)"
  nown = 0
  for (k = 1; k <= nopp; k++) {
    ow = o[k, 4]; gsub(/\([^)]*\)/, "", ow); m = 0; delete toks   # an owner is named outside parentheses
    while (match(ow, /plan-[0-9]+|UNOWNED/)) { toks[++m] = substr(ow, RSTART, RLENGTH); ow = substr(ow, RSTART + RLENGTH) }
    for (j = 1; j <= m; j++) { w = toks[j]; if (!(w in ownseen)) { ownseen[w] = 1; owners[++nown] = w }; rowowner[k, w] = 1 }
  }
  ncombo = split("plan-0636+plan-0651 plan-0636+plan-0651+plan-0645", combos, " ")
  for (j = 1; j <= ncombo; j++) owners[nown + j] = combos[j]
  for (j = 1; j <= nown + ncombo; j++) { w = owners[j]; m = split(w, parts, "+")
    ucs = 0; ucn = 0; uas = 0; un = 0; rowsl = ""
    for (k = 1; k <= nopp; k++) { hit = 0; for (p = 1; p <= m; p++) if ((k, parts[p]) in rowowner) hit = 1
      if (hit) rowsl = rowsl " " o[k, 2] }
    for (i = 1; i <= ncase; i++) { c = casename[i]; if (!(c in inset)) continue; hit = 0
      for (k = 1; k <= nopp && !hit; k++) if ((k, c) in names_of) for (p = 1; p <= m; p++) if ((k, parts[p]) in rowowner) hit = 1
      if (hit) { ucs += lcs[c]; ucn += ncs[c]; uas += las[c]; un++ } }
    printf "  %-30s %3d cases  CL/SJ %s (net %s)  A/SJ %s   rows:%s\n", w, un, pct(ucs / Tcs), pct(ucn / Ncs), pct(uas / Tas), rowsl }
  print ""

  for (pair = 1; pair <= 2; pair++) {
    e = (pair == 1 ? CL : RA)
    n = rank(e, SJ, ord)
    printf "== THE 20 LARGEST %s / Saxon-HE/J RATIOS (of the %d cases both pass) AND THE ROWS NAMING THEM\n", e, n
    unc = 0
    for (i = 1; i <= 20 && i <= n; i++) { c = ord[i]; rl = ""
      for (k = 1; k <= nopp; k++) if ((k, c) in names_of) rl = rl " " o[k, 2]
      if (rl == "") { rl = " UNCOVERED"; unc++ }
      printf "  %-28s %6.2fx  %9.2f ms  %9.2f ms  %s\n", c, rr[c], ms[c, e], ms[c, SJ], rl }
    printf "  named by some row: %d of %d\n\n", (n < 20 ? n : 20) - unc, (n < 20 ? n : 20)
  }

  print "== THE STAGES, CL against Saxon-HE/J over the shared set (plan-0644's stage tables; geometric means at the 0.1 ms grain)"
  nst = split("compile parse transform+serialise", stn, " ")
  for (i = 1; i <= ncase; i++) { c = casename[i]; if (!(c in inset)) continue
    split(clst[c], a, "\t"); split(sjst[c], b, "\t")
    cv[1] = a[4]; cv[2] = a[5]; cv[3] = a[6] + a[7]; sv[1] = b[4]; sv[2] = b[5]; sv[3] = b[6]
    for (j = 1; j <= nst; j++) { scl[j] += cv[j]; ssj[j] += sv[j]; tot += cv[j]
      gl[j] += log(ratio(cv[j], sv[j])); gn[j]++ } }
  for (j = 1; j <= nst; j++)
    printf "  %-20s %7.3fx (%d)  CL %6.0f ms, Saxon-HE/J %6.0f ms, %s of CL's time\n", stn[j], (gn[j] ? exp(gl[j] / gn[j]) : 0), gn[j], scl[j], ssj[j], pct(tot > 0 ? scl[j] / tot : 0)
  print ""

  print "== ADMISSION.md's SHARED-VALUE THRESHOLD, its first half (route A past 1.5x CL on a case both pass; the second half,"
  print "   half the sampled bytes under Cx::local's clone, needs route A's SPEEDO_SITES sampler and is not in these tables)"
  n = rank(RA, CL, ord); hits = 0
  for (i = 1; i <= n; i++) { c = ord[i]; if (rr[c] <= 1.5) break; hits++
    printf "  %-28s %6.2fx  route A %9.2f ms, CL %9.2f ms\n", c, rr[c], ms[c, RA], ms[c, CL] }
  if (!hits) print "  none of the cases both pass"
  printf "  route A slower than CL on %d of the %d cases both pass\n", 0 + slower(n), n
}

function slower(n,    i, m) { m = 0; for (i = 1; i <= n; i++) if (rr[ord[i]] > 1) m++; return m }
