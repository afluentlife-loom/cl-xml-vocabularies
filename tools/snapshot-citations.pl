#!/usr/bin/perl
# tools/snapshot-citations.pl — the published tree's citations of the
# unpublished process record (internal record of 2026-11-30, decision of 2026-11-29): census, rewrite,
# check. tools/public-snapshot.sh runs rewrite and check on its tree.
#
#   perl tools/snapshot-citations.pl census  DIR IDS       # form x position x file kind
#   perl tools/snapshot-citations.pl rewrite DIR IDS ORIG  # rewrite DIR in place; each
#                                                          # changed file's original under ORIG
#   perl tools/snapshot-citations.pl check   ORIG DIR IDS  # the rewrite's three checks
#
# IDS is a file of record ids (internal record of 2026-10-24, internal record of 2026-10-24 ...) and record file names
# (plan-0001-slug.xml), one per line: the records the published tree does
# not carry. A CITATION is one of those ids,
# or a path into internal record docs/investigations/, internal record docs/rules.md or internal record docs/view/. Each is
# rewritten to a stable form, "internal record ID" (a record's file or its
# directory: "internal record ID", a file in its directory "internal record
# ID (REST)"), any other such path to "internal record PATH" — ONLY where it
# is prose: Markdown and plain text throughout; in Lisp and data (.lisp .asd
# .sexp) comments and the strings with whitespace in them; in XML comments
# and the text nodes with whitespace in them; in shell, awk, Python, RELAX NG
# compact, Kotlin and the like their comments. Everything else — a symbol, a
# string with no whitespace, an attribute value, a file kind not listed — is
# an IDENTIFIER, which a reader does not follow and the code may read; it is
# left as it is and counted (the residue).
#
# DATES AND HARDWARE (internal record of 2026-12-08, decision of 2026-12-06). An IDS line may carry a
# date after a tab ("internal record of 2026-10-24<TAB>2026-10-24", the record's opened date):
# a record id with a date is then rewritten to "internal record of DATE",
# the id itself gone. A line "decision-N<TAB>DATE" (the register's row date)
# makes a decision number in prose — "decision N", "decisions N and M",
# "decision Na" — read "decision of DATE" (decision of 2026-12-06: public pages show
# the date, never the number). The host names in tools/snapshot-hardware.txt
# (beside this script; NAME<TAB>HARDWARE lines) are rewritten in prose to
# the hardware they name (the precedent of commit 7ed6592ad: "measurement
# provenance names the hardware, not the host"). Each in prose positions
# only, as the citations are; a number or host with no entry is left.
#
# LINKED DECISION NUMBERS (internal record of 2026-12-08; decision of 2026-12-08). A decision number
# that is the text of a link to a rev: URI ([decision N](rev:...) in
# Markdown, <a href="rev:...">decision N</a> in HTML) is left as it is: the
# reader opens the row. REVMAP then maps each such link to the register at
# a development commit onto a PUBLISHED repository's commit whose row N is
# byte-equal (the first found in the REPOs given, newest first), as
# rev:NAME@COMMIT/..., NAME the repository's directory less .git; a link
# no published commit carries, or one not at a full SHA, refuses: exit 1,
# each named, nothing written.
#
#   perl tools/snapshot-citations.pl revmap DIR SRC ORIG REPO...
#   perl tools/snapshot-citations.pl revmap --held DIR SRC ORIG
#
# THE REGISTER HELD (decision of 2026-12-14, internal record of 2026-12-14). An IDS line "register<TAB>
# held" says the register is not published (tools/public-snapshot.sh's
# REGISTER): a Markdown link [decision N](rev:...register.xml#...row[@n='N'])
# in prose — a Markdown file, or a prose position of any other kind — is
# then rewritten, link and all, to "decision of DATE" (N's row date, as for
# a bare number); a link whose row has no date, whose pointer names another
# row, or that is an HTML anchor (the markup is the file's code) is left.
# REVMAP --HELD maps nothing: a register link still in the tree refuses,
# exit 1, each named.
#
# CHECK: (1) every changed Lisp/XML/comment file's code skeleton (the file
# with its prose positions blanked) is the original's, byte for byte; (2) a
# second rewrite changes nothing; (3) no prose position still holds a
# citation not in the rewritten form. Exit 0 all hold, 1 any fails (its
# lines printed), 2 usage.
use strict; use warnings; use File::Find; use File::Path qw(make_path);

my ($mode, @a) = @ARGV;
# IDS lines are record ids (internal record of 2026-10-24) and record file names (plan-0001-slug.xml).
my (%ID, %RECFILE, %DATE, %DEC, @HW, $HELD);
my $IDRE = qr/[a-z]+-\d{4}/;
sub load_ids { my ($f) = @_; open my $h, '<', $f or die "no ids $f\n";
  while (<$h>) { chomp; my ($k, $d) = split /\t/;
    if ($k =~ /^decision-(\d+)$/) { $DEC{$1} = $d if defined $d }
    elsif ($k eq 'register') { $HELD = 1 if ($d // '') eq 'held' }
    elsif ($k =~ /^[a-z]+-\d+$/) { $ID{$k} = 1; $DATE{$k} = $d if defined $d && $d =~ /^\d{4}-\d\d-\d\d$/ }
    elsif ($k =~ /^([a-z]+-\d+)-.*\.xml$/) { $RECFILE{$k} = $1 } } close $h;
  (my $hf = $0) =~ s{[^/]*$}{snapshot-hardware.txt};
  if (open my $w, '<', $hf) { while (<$w>) { chomp; next if /^#/ || !/\t/; my ($n, $hw) = split /\t/, $_, 2;
      push @HW, [qr/(?<![\w-])\Q$n\E(?![\w-]|\.[a-z])/, $hw] } close $w } }
sub cite { my ($id, $rest) = @_; return undef unless $ID{$id};
  return "internal record of $DATE{$id}" if $DATE{$id};
  return defined $rest ? "internal record $id ($rest)" : "internal record $id" }
my $DECRE = qr/\b([Dd])ecision(s?)((?: |-)\d+[a-z]?(?![\w-])(?:(?:, | and | or |, and )\d+[a-z]?(?![\w-]))*)/;
our $NODEC = 0;
my $URI = qr{rev:[^\s()"<>]*(?:\([^\s()"<>]*\)[^\s()"<>]*)*};
my $LINKMD = qr{\[[^\]\n]*\]\((?:[^()\s]|\([^()\s]*\))+\)};
sub unlinked { my ($t) = @_; $t =~ s{\[[Dd]ecision \d+\]\($URI\)}{ }g;
  $t =~ s{<a\s[^>]*?href="$URI"[^>]*>\s*[Dd]ecision \d+\s*</a>}{ }g; return $t }
sub revlink_tag { $_[0] =~ /^<a\s[^>]*?href="rev:/ }
# A held register's Markdown link to row N, as "decision of DATE" (or undef: left).
my $HELDLINK = qr{\[([Dd])ecision (\d+)\]\(($URI)\)};
sub held_link { my ($d, $n, $u) = @_;
  return undef unless $HELD && $DEC{$n} && $u =~ m{/docs/decisions/register\.xml#.*\@n='(\d+)'} && $1 == $n;
  return "${d}ecision of $DEC{$n}" }
sub held_text { my ($t) = @_; $t =~ s{$HELDLINK}{ held_link($1, $2, $3) // $& }ge if $HELD; return $t }
sub decisions_text { my ($t) = @_; return $t unless %DEC && !$NODEC;
  $t =~ s{$DECRE}{ my ($all, $d, $pl, $list) = ($&, $1, $2, $3); my @n = $list =~ /(\d+)[a-z]?/g;
    if (grep { !$DEC{$_} } @n) { $all } else { my $j = $list; $j =~ s/^[ -]//; $j =~ s/(\d+)[a-z]?/$DEC{$1}/g; "${d}ecision$pl of $j" } }ge;
  return $t }
sub hardware_text { my ($t) = @_; $t =~ s/$_->[0]/$_->[1]/g for @HW; return $t }

# ------------------------------------------------------------ file kinds
sub kind { my ($rel) = @_; my ($b) = $rel =~ m{([^/]+)$};
  return 'lisp'  if $b =~ /\.(?:lisp|asd|sexp|lsp|cl)$/i;
  return 'xml'   if $b =~ /\.(?:xml|xsl|xslt|xsd|xhtml|html|htm|svg|rng|sch|xpl|xspec|wsdl|rdf|owl|xpr)$/i;
  return 'md'    if $b =~ /\.(?:md|markdown)$/i;
  return 'text'  if $b =~ /\.(?:txt|org|rst)$/i || $b =~ /^(?:README|NOTICE|LICENSE|CONTRIBUTING|SECURITY|COPYING)$/;
  return 'hash'  if $b =~ /\.(?:sh|bash|awk|py|pl|pm|rb|rnc|toml|ya?ml|conf|cfg|mk|tsv)$/i || $b =~ /^(?:Makefile|\.gitignore|\.gitattributes)$/ || $b =~ /^\.[a-z]+ignore$/;
  return 'slash' if $b =~ /\.(?:kt|kts|java|js|ts|c|h|cc|cpp|rs|swift|go|css|scala|gradle)$/i;
  return 'other' }

# Segments: [PROSE?, TEXT, POSITION]; concatenated, the file.
sub segs_lisp { my ($s) = @_; my @o; my $code = "";
  my $flush = sub { push @o, [0, $code, "code"] if length $code; $code = "" };
  while (1) { last if (pos($s) // 0) >= length $s;
    if ($s =~ /\G(;[^\n]*)/gc) { $flush->(); push @o, [1, $1, "comment"] }
    elsif ($s =~ /\G#\|/gc) { my ($i, $d) = (pos($s) - 2, 1);
      while ($d && $s =~ /\G.*?(\|#|#\|)/gcs) { $d += $1 eq "#|" ? 1 : -1 }
      pos($s) = length $s if $d; $flush->(); push @o, [1, substr($s, $i, pos($s) - $i), "comment"] }
    elsif ($s =~ /\G(#\\(?:[A-Za-z][A-Za-z0-9_+-]*|.))/gcs) { $code .= $1 }
    elsif ($s =~ /\G("[^"\\]*(?:\\.[^"\\]*)*"?)/gcs) { my $t = $1; $flush->(); my $p = $t =~ /\s/ ? 1 : 0;
      push @o, [$p, $t, ($p ? "string" : "string-identifier")] }
    elsif ($s =~ /\G(\|[^|\\]*(?:\\.[^|\\]*)*\|?)/gcs) { $code .= $1 }
    elsif ($s =~ /\G([^;#"|]+|.)/gcs) { $code .= $1 }
    else { last } }
  $flush->(); return @o }
sub segs_xml { my ($s) = @_; my @o;
  while ($s =~ /\G(?:(<!--.*?-->)|(<!\[CDATA\[.*?\]\]>)|(<[!?][^>]*>)|(<[^>]*>)|([^<]+))/gcs) {
    my ($m1, $m2, $m3, $m4, $m5) = ($1, $2, $3, $4, $5);
    if (defined $m1) { push @o, [1, $m1, 'comment'] }
    elsif (defined $m2) { push @o, [($m2 =~ /\S\s+\S/ ? 1 : 0), $m2, 'cdata'] }
    elsif (defined $m3) { push @o, [0, $m3, 'declaration'] }
    elsif (defined $m4) { push @o, [0, $m4, 'tag-attribute'] }
    else { my $t = $m5; push @o, [($t =~ /\S\s+\S/ ? 1 : 0), $t, ($t =~ /\S\s+\S/ ? 'text' : 'text-identifier')] } }
  my $rest = substr($s, pos($s) // 0); push @o, [0, $rest, 'tag-attribute'] if length $rest;
  return @o }
sub segs_lines { my ($s, $re) = @_; my @o;
  for my $line (split /(?<=\n)/, $s) {
    if ($line =~ $re) { my $k = $-[1]; push @o, [0, substr($line, 0, $k), 'code'] if $k; push @o, [1, substr($line, $k), 'comment'] }
    else { push @o, [0, $line, 'code'] } }
  return @o }
sub segs_slash { my ($s) = @_; my @o;
  while ($s =~ /\G(?:(\/\*.*?\*\/)|(\/\/[^\n]*)|("(?:[^"\\\n]|\\.)*")|([^\/"]+|.))/gcs) {
    if (defined $1 || defined $2) { push @o, [1, $1 // $2, 'comment'] } else { push @o, [0, $3 // $4, 'code'] } }
  return @o }
sub segments { my ($kind, $s) = @_;
  return segs_lisp($s) if $kind eq 'lisp';
  return segs_xml($s) if $kind eq 'xml';
  return segs_lines($s, qr/(?:^|(?<=\s))(#.*)$/s) if $kind eq 'hash';
  return segs_slash($s) if $kind eq 'slash';
  return ([1, $s, 'prose']) if $kind eq 'md' || $kind eq 'text';
  return ([0, $s, 'other-file']) }

# ------------------------------------------------------------ the rewrite
my $P = qr/(?<!internal record )/;
my $UP = qr{(?:\.\./)*docs/};
sub rewrite_text { my ($t) = @_; $t = held_text($t);
  $t =~ s{$P$UP(investigations/)($IDRE)/([A-Za-z0-9_*-]+(?:[./][A-Za-z0-9_*-]+)*)}{ cite($2, $3) // $& }ge;
  $t =~ s{$P$UP(investigations/)($IDRE)(?:-[A-Za-z0-9_-]*[A-Za-z0-9])?(?:\.xml)?(?![\w/-])/?}{ cite($2) // $& }ge;
  $t =~ s{$P((?:\.\./)*)(docs/(?:investigations/|rules\.md|view/))}{internal record $2}g;
  $t =~ s{(?<![\w/.-])$P(($IDRE)-[A-Za-z0-9_.-]*\.xml)(?![\w-])}{ $RECFILE{$1} ? cite($RECFILE{$1}) // $& : $& }ge;
  $t =~ s{(?<![\w/.-])$P($IDRE)(?![\w-])}{ cite($1) // $& }ge;
  return hardware_text(decisions_text($t)) }
# Markdown: a link to an unpublished path loses its target, keeping its text.
sub unpublished_target { my ($from, $target) = @_;
  return undef if $target =~ m{^[a-z]+:}i; (my $p = $target) =~ s/#.*//; return undef if $p eq '';
  my @d = split m{/}, $from; pop @d; for my $x (split m{/}, $p) { if ($x eq '..') { pop @d } elsif ($x ne '.') { push @d, $x } }
  my $r = join '/', @d;
  return $r if $r =~ m{^docs/(?:investigations(?:/|$)|rules\.md$|view(?:/|$))};
  return undef }
sub rewrite_md { my ($rel, $t) = @_; $t = held_text($t);
  $t =~ s{\[([^\]\n]*)\]\(((?:[^()\s]|\([^()\s]*\))+)\)}{ my ($x, $u) = ($1, $2); my $r = unpublished_target($rel, $u);
    if (defined $r) { my $c = rewrite_text($r); $c = "internal record $r" if $c eq $r; my $x2 = rewrite_text($x);
      ($x2 =~ /\Q$c\E/ ? $x2 : "$x2 ($c)") } else { "[$x]($u)" } }ge;
  # what is left outside the links, link targets kept as they are
  my @p = split /($LINKMD)/, $t;
  for my $i (0 .. $#p) { next if $i % 2; $p[$i] = rewrite_text($p[$i]) }
  for my $i (grep { $_ % 2 } 0 .. $#p) { local $NODEC = $p[$i] =~ /\]\(rev:/;
    $p[$i] =~ s{^\[([^\]\n]*)\]}{'[' . rewrite_text($1) . ']'}e }
  return join '', @p }
# Whether TEXT holds anything a citation could be (most of the tree does not).
sub candidate { my ($s) = @_; return 1 if $s =~ m{docs/(?:investigations/|rules\.md|view/)};
  return 1 if $HELD && $s =~ m{/docs/decisions/register\.xml#};
  if (%DEC) { while ($s =~ /$DECRE/g) { return 1 if grep { $DEC{$_} } $3 =~ /(\d+)/g } }
  for my $h (@HW) { return 1 if $s =~ $h->[0] }
  while ($s =~ m{(?<![\w/.-])($IDRE)}g) { return 1 if $ID{$1} } return 0 }
sub rewrite_file { my ($rel, $s) = @_; my $k = kind($rel);
  return $s unless candidate($s);
  return rewrite_md($rel, $s) if $k eq 'md';
  my @g = segments($k, $s);
  return join '', map { local $NODEC = $_ && revlink_tag($g[$_ - 1][1]); $g[$_][0] ? rewrite_text($g[$_][1]) : $g[$_][1] } 0 .. $#g }
sub skeleton { my ($rel, $s) = @_; my $k = kind($rel); return '' if $k eq 'md' || $k eq 'text';
  return join '', map { $_->[0] ? "\x{1}$_->[2]\x{1}" : $_->[1] } segments($k, $s) }

# ------------------------------------------------------------ mentions
sub mentions { my ($t) = @_; my @m;
  while ($t =~ m{((?:\.\./)*docs/(?:investigations/|rules\.md|view/)[^\s"'<>)\]]*)|(?<![\w/.-])($IDRE)((?:-[A-Za-z0-9_.-]*\.xml)?)(?![\w-])}g) {
    my ($path, $id, $file) = ($1, $2, $3); my $at = $-[0];
    next if defined $id && !($file eq "" ? $ID{$id} : $RECFILE{"$id$file"});
    my $done = substr($t, ($at < 16 ? 0 : $at - 16), ($at < 16 ? $at : 16)) =~ /internal record $/ ? 1 : 0;
    my $form = defined $path ? ($path =~ /investigations/ ? "path:investigations" : $path =~ /rules\.md/ ? "path:rules.md" : "path:view")
                             : ($file eq "" ? "id:" : "file:") . (split /-/, $id)[0];
    push @m, [$form, $done] }
  return @m }

sub text_files { my ($dir) = @_; my @f;
  find({ no_chdir => 1, wanted => sub { return unless -f $_ && !-l $_; (my $r = $File::Find::name) =~ s{^\Q$dir\E/?}{};
    return if $r =~ m{^\.git/}; push @f, $r } }, $dir);
  return sort @f }
sub slurp { my ($p) = @_; open my $h, '<:raw', $p or return undef; local $/; my $s = <$h>; close $h;
  return undef if index(substr($s, 0, 8000), "\0") >= 0; return $s }
sub spit { my ($p, $s) = @_; open my $h, '>:raw', $p or die "cannot write $p\n"; print $h $s; close $h }

if (($mode // '') eq 'census') {
  my ($dir, $ids) = @a; load_ids($ids); my (%c, %files, %kf, $plain);
  for my $r (text_files($dir)) { my $s = slurp("$dir/$r"); next unless defined $s; my $k = kind($r); my $n = 0;
    $plain++ while $s =~ /\b(?:plan|ab|ra|inc)-\d{4}\b/g;
    next unless candidate($s);
    for my $g (segments($k, $s)) { for my $m (mentions($g->[1])) {
      my $pos = $g->[0] ? 'prose' : "identifier:$g->[2]"; $c{"$k\t$pos\t$m->[0]"}++; $n++ } }
    if ($n) { $files{$r} = $n; $kf{$k}++ } }
  my (%byp, %byf, $tot); for (keys %c) { my ($k, $p, $f) = split /\t/; $byp{$p =~ /^identifier/ ? $p : 'prose'} += $c{$_}; $byf{$f} += $c{$_}; $tot += $c{$_} }
  printf "mentions %d in %d files (a plain \\b(plan|ab|ra|inc)-NNNN\\b count: %d)\n", $tot, scalar(keys %files), $plain;
  print "by form: ", join(', ', map { "$_ $byf{$_}" } sort keys %byf), "\n";
  print "by position: ", join(', ', map { "$_ $byp{$_}" } sort keys %byp), "\n";
  print "files by kind: ", join(', ', map { "$_ $kf{$_}" } sort keys %kf), "\n";
  print "kind\tposition\tform\tcount\n"; print "$_\t$c{$_}\n" for sort keys %c;
  my %pf; for my $r (keys %files) { my ($t) = $r =~ m{^([^/]+)/} ? ($1) : ('.'); $pf{$t}++ }
  print "files by top directory: ", join(', ', map { "$_/ $pf{$_}" } sort keys %pf), "\n";
} elsif (($mode // '') eq 'rewrite') {
  my ($dir, $ids, $orig) = @a; load_ids($ids); my ($files, $before, $after) = (0, 0, 0);
  for my $r (text_files($dir)) { my $s = slurp("$dir/$r"); next unless defined $s; my $t = rewrite_file($r, $s); next if $t eq $s;
    my $o = "$orig/$r"; (my $od = $o) =~ s{/[^/]*$}{}; make_path($od); spit($o, $s); spit("$dir/$r", $t); $files++ }
  print "citations: $files files rewritten\n";
} elsif (($mode // '') eq 'check') {
  my ($orig, $dir, $ids) = @a; load_ids($ids); my ($n, @bad, $left) = (0); my %left;
  for my $r (text_files($orig)) { $n++; my $o = slurp("$orig/$r"); my $t = slurp("$dir/$r");
    if (!defined $t) { push @bad, "$r: missing after the rewrite"; next }
    push @bad, "$r: its code changed (the skeleton differs)" if skeleton($r, $o) ne skeleton($r, $t);
    push @bad, "$r: a second rewrite changes it" if rewrite_file($r, $t) ne $t }
  for my $r (text_files($dir)) { my $s = slurp("$dir/$r"); next unless defined $s; my $k = kind($r);
    my @g = segments($k, $s);
    for my $i (0 .. $#g) { my $g = $g[$i]; next unless $g->[0]; for my $m (mentions($g->[1])) { $left{$r}++ unless $m->[1] }
      my $u = ($i && revlink_tag($g[$i - 1][1])) ? '' : unlinked($g->[1]);
      $left{$r}++ if decisions_text($u) ne $u || hardware_text($g->[1]) ne $g->[1] } }
  # a Markdown link target is not prose: rewritten links keep none, kept links are shipped paths
  push @bad, "$_: $left{$_} citation(s) left in prose" for sort keys %left;
  print "citations check: $n rewritten files; ", scalar(@bad), " failure(s)\n"; print "  $_\n" for @bad[0 .. ($#bad < 19 ? $#bad : 19)];
  exit(@bad ? 1 : 0);
} elsif (($mode // '') eq 'revmap') {
  my $held = @a && $a[0] eq '--held' ? shift @a : undef;
  my ($dir, $src, $orig, @repos) = @a; my (%row, %map, @bad, %todo);
  my $REG = 'docs/decisions/register.xml';
  my $RE = qr{rev:cl-xml-vocabularies\@([^/\s"<>]+)/\Q$REG\E#[^\s"<>]*?\@n='(\d+)'};
  my $rowof = sub { my ($x, $n) = @_; defined $x && $x =~ m{(<row n="$n"[\s>].*?</row>)}s ? $1 : undef };
  for my $r (text_files($dir)) { my $s = slurp("$dir/$r"); next unless defined $s && $s =~ /rev:cl-xml-vocabularies\@/;
    while ($s =~ /$RE/g) { $todo{$r}{"$1 $2"} = 1 } }
  if ($held) { # the register is not published: no link to it may be left
    my @h = map { my $r = $_; map { my ($sha, $n) = split / /; "$r: decision $n at $sha" } sort keys %{$todo{$r}} } sort keys %todo;
    if (@h) { print "rev links: ", scalar(@h), " left while the register is held (not published; only a Markdown [decision N] link to a dated row is written as its date)\n";
      print "  HELD $_\n" for @h; exit 1 }
    print "rev links: none left (the register is held)\n"; exit 0 }
  my @pub = map { my $g = $_; [($g =~ m{([^/]+?)(?:\.git)?/?$})[0], $g,
    [split /\n/, `git --git-dir='$g' rev-list --all 2>/dev/null`]] } grep { -d } @repos;
  for my $k (sort { $a cmp $b } map { keys %$_ } values %todo) { next if exists $map{$k}; my ($sha, $n) = split / /, $k;
    my $want = $sha =~ /^[0-9a-f]{40}$/ ? $rowof->(scalar `git -C '$src' show '$sha:$REG' 2>/dev/null`, $n) : undef;
    $map{$k} = undef; next unless defined $want;
    PUB: for my $p (@pub) { for my $c (@{$p->[2]}) {
        my $b = $row{"$p->[1] $c"} //= `git --git-dir='$p->[1]' show '$c:$REG' 2>/dev/null`;
        if (($rowof->($b, $n) // '') eq $want) { $map{$k} = "$p->[0]\@$c"; last PUB } } } }
  for my $r (sort keys %todo) { push @bad, map { my ($sha, $n) = split / /; "$r: decision $n at $sha" } grep { !defined $map{$_} } sort keys %{$todo{$r}} }
  if (@bad) { print "rev links: ", scalar(@bad), " unmappable (no published commit holds the row)\n"; print "  UNMAPPABLE $_\n" for @bad; exit 1 }
  for my $r (sort keys %todo) { my $s = slurp("$dir/$r"); my $o = "$orig/$r";
    unless (-e $o) { (my $od = $o) =~ s{/[^/]*$}{}; make_path($od); spit($o, $s) }
    $s =~ s{rev:cl-xml-vocabularies\@([^/\s"<>]+)(/\Q$REG\E#[^\s"<>]*?\@n='(\d+)')}{"rev:" . $map{"$1 $3"} . $2}ge; spit("$dir/$r", $s) }
  printf "rev links: %d file(s) mapped\n", scalar keys %todo;
} else { die "usage: snapshot-citations.pl census DIR IDS | rewrite DIR IDS ORIG | check ORIG DIR IDS | revmap DIR SRC ORIG REPO...\n" }
