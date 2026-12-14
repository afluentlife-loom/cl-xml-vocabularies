#!/usr/bin/perl
# tools/audience-lint.pl — the audience lint (internal record of 2026-12-06 design b, built by
# internal record of 2026-12-08; decision of 2026-12-06 gave it its report mode): what the published pages
# say to a reader who does not share the project's history, counted.
#
#   perl tools/audience-lint.pl report ROOT          # per page, TSV, then the totals
#   perl tools/audience-lint.pl summary ROOT         # the totals only
#   perl tools/audience-lint.pl ledger ROOT          # page<TAB>kind-1 count, the ledger form
#   perl tools/audience-lint.pl check ROOT LEDGER    # exit 1 when a page's kind-1 count
#                                                    # grew past its ledger row
#
# ROOT is a tree: the development tree (a git checkout; its tracked files are
# the candidates) or a snapshot's tree (every file under it). THE PAGES are the
# candidates that are .md, .html or .xhtml, less the paths
# tools/public-snapshot.sh's NOT_PUBLISHED names (read from ROOT's own copy
# of the script, so the lint and the snapshot cannot disagree on what ships),
# less test fixtures and the literate tools' examples (internal record of 2026-12-06 S1's set).
#
# THE KINDS (internal record of 2026-12-06's census, its instruments/kinds.pl patterns):
#   kind 1, internal identifiers: record ids, decision numbers, integration
#     names, host names, worker names, agent model names, branch names, paths
#     into what is not published, David by name;
#   kind 2, house vocabulary used without explanation: the CORE terms, and the
#     AMBIGUOUS ones (a house sense mixed with an ordinary or a spec sense),
#     reported apart (kind 2a).
# Kinds 3 and 4 (internal concerns, presumed shared history) are a reader's
# judgement, not a word list's: the lint routes pages to a reader, it does
# not judge them.
#
# ONLY PROSE IS COUNTED: fenced code, inline code spans, HTML comments and
# (in HTML) code, pre, script and style elements and the tags themselves are
# blanked first. A case name such as `plan-0797-recc-...` in a code span is
# an identifier a harness reads (decision of 2026-12-06 keeps it), not prose.
#
# THE AUDIENCE of a page (internal record of 2026-12-06 design a) is declared in its first lines:
# in Markdown `<!-- audience: contributor -->`, in XHTML
# `<meta name="audience" content="history"/>`; one of user, conformance,
# contributor, history. A page without one takes the audience
# data/audience.tsv gives its path (PREFIX<TAB>AUDIENCE lines, the longest
# prefix wins: a whole directory declared at once, as docs/backlog/ is,
# whose grammar has no place for the meta element); a page with neither is
# a USER page, the strictest.
# The report says each page's audience; check judges every audience alike,
# by growth only (a page's ledger row is its kind-1 count when the ledger was
# written; a page not in the ledger has 0).
#
# LINKED DECISION NUMBERS (internal record of 2026-12-08; decisions of 2026-12-08, 2026-12-08). A decision
# number is allowed in prose only as a link whose text is "decision N" and
# whose target is the rev: URI of register row N at a FULL commit:
#   rev:cl-xml-vocabularies@SHA40/docs/decisions/register.xml#xmlns(d=urn:cl-xml-vocabularies:decisions)xpointer(/d:register/d:row[@n='N'])
# as Markdown [decision N](URI) or HTML <a href="URI">decision N</a>. Such a
# link is not counted when the row exists at SHA in ROOT's git and is not
# marked private="yes"; otherwise it is counted as kind 1 AND refused by
# check whatever the ledger says, by name: UNPINNED (not a 40-hex SHA),
# DANGLING (another repo, path or pointer, an unknown commit, no row N),
# PRIVATE. An unlinked number is counted, as before.
#
# PLACEHOLDERS (internal record of 2026-12-08; decision of 2026-12-08, the standard's rule 7): a note to
# the maintainer or an unresolved marker in prose — "[pending]", "[TODO]",
# "[TBD]", "TODO:", "FIXME", "TBD", "for X to confirm" — is counted
# (report's last column); check REFUSES it on user and conformance pages,
# whatever the ledger, and only reports it on contributor and history
# pages. A figure not yet measured says "not yet measured".
#
# MADE (internal record of 2026-12-08; decision of 2026-12-08, the standard's rule 15): every published
# page says how it was made, in its first lines — `<!-- made: hand -->`,
# `generated`, `ai-drafted` (AI-drafted, not yet reviewed; internal record of 2026-12-08) or
# `ai-drafted+reviewed` in Markdown, `<meta name="made" content="..."/>` in
# XHTML. check refuses a page with none, or with another
# value, by name. A tree states the rule by keeping data/made-unmarked.tsv
# (a page a line): the pages that lacked a marker when the rule came, each
# allowed until it is marked; a listed page that carries one is refused as
# stale, so the list only falls. A tree with no such file is not judged
# (the self-tests' scratch trees). The review behind ai-drafted+reviewed is
# a register row or a commit trailer, not the marker.
#
# Exit: 0 (report, summary, ledger; check with no growth) · 1 check found
# growth · 2 usage.
use strict; use warnings; no warnings "once";

my ($mode, $root, $ledger) = @ARGV;
die "usage: audience-lint.pl report|summary|ledger ROOT | check ROOT LEDGER\n"
  unless defined $mode && $mode =~ /^(?:report|summary|ledger|check)$/ && defined $root && -d $root
     && ($mode ne 'check' || (defined $ledger && -f $ledger));

my %K1 = (
  'record-id'        => qr/\b(?:plan|ra|ab|inc)-\d{3,4}\b/,
  'decision-no'      => qr/\bdecisions?[ -]\d{2,4}\b|\bdecision-\d+\b|\bd\d{3,4}\b(?=[,;) ])/i,
  'integration'      => qr/\bi(?:[1-4]\d\d)\b/,
  'host'             => qr/\bm4(?:\.local)?\b|\bm5\b|\bthe Intel\b|\bWSL\b|\bthe M5\b/,
  'worker'           => qr/\b(?:intel|wsl|m4|m5)-[a-z0-9]{2,5}\b|\borchestrator\b|\bscene session\b/i,
  'agent'            => qr/\b(?:Claude|Fable|Opus|Sonnet|Haiku)\b(?!-)/,
  'unpublished-path' => qr{\.claude/|\bmemory/(?:narrative|project_|feedback_)|\bnarrative/[a-z]|\bCLAUDE\.md\b|\bdocs/rules\.md\b|\bdocs/view/|\bfeedback_[a-z_]+},
  'branch'           => qr/\b(?:play|local)\/[a-z0-9][a-z0-9.-]+/,
  'david'            => qr/\bDavid\b/,
);
my %K2 = (
  'gate'        => qr/\b(?:the|a|full|cheap|green|red|landing|part)[- ]gate\b|\bgate(?:'s|s| run| check| suite| label|-only)\b|\bgated\b/i,
  'booked'      => qr/\bbook(?:ed|ing|s)?\b(?! ?(?:shelf|keeping))/i,
  'lane'        => qr/\blanes?\b/i,
  'ratchet'     => qr/\bratchet(?:s|ed|ing)?\b/i,
  'census'      => qr/\bcensus(?:es)?\b/i,
  'oracle'      => qr/\boracles?\b/i,
  'arm'         => qr/\b(?:falsification |the |an |each |one )arms?\b|\barms\b/i,
  'band'        => qr/\bbands?\b/i,
  'door'        => qr/\bdoors?\b/i,
  'seam'        => qr/\bseams?\b/i,
  'arc'         => qr/\barcs?\b/i,
  'rung'        => qr/\brungs?\b/i,
  'bucket'      => qr/\bbuckets?\b/i,
  'drain'       => qr/\bdrain(?:s|ed|ing)?\b/i,
  'ledger'      => qr/\bledgers?\b/i,
  'floor/ceiling' => qr/\b(?:floor|ceiling)s?\b/i,
  'cold/warm'   => qr/\b(?:cold|warm)(?: image| run| load|ly)?\b/i,
  'green/red'   => qr/\b(?:went |goes |stays |turned |is |are |was |all )(?:green|red)\b|\b(?:green|red)s?\b(?= (?:gate|run|label|suite))/i,
  'pinned'      => qr/\bpin(?:s|ned|ning)?\b/i,
  'cell'        => qr/\bcells?\b/i,
  'narrative'   => qr/\bnarratives?\b/i,
  'survey'      => qr/\bsurveys?\b/i,
  'frontier'    => qr/\bfrontiers?\b/i,
  'falsify'     => qr/\bfalsif\w*/i,
  'the record'  => qr/\b(?:the|its|a) (?:process |investigation )?records?\b/i,
  'brief'       => qr/\b(?:the|its|a) brief\b/i,
  'land'        => qr/\b(?:land(?:s|ed|ing)?)\b(?! ?(?:scape|mark))/i,
  'image'       => qr/\b(?:the|an?|one|pinned|cold|warm|release|development) images?\b/i,
  'worktree'    => qr/\bworktrees?\b/i,
  'honest'      => qr/\bhonest(?:ly)?\b/i,
  'verdict'     => qr/\bverdicts?\b/i,
  'judgment'    => qr/\bjudg(?:e)?ments?\b/i,
  'substrate'   => qr/\bsubstrates?\b/i,
  'instrument'  => qr/\binstruments?\b/i,
  'probe'       => qr/\bprob(?:e|es|ed|ing)\b/i,
  'label'       => qr/\b(?:the|a|its|gate) labels?\b|\blabels?\b(?= (?:run|green|red))/i,
  'load-bearing'=> qr/\bload-bearing\b/i,
  'scaffold'    => qr/\bscaffold\w*/i,
  'receptionist'=> qr/\breceptionist\b/i,
  'parity'      => qr/\bparity\b/i,
  'regime'      => qr/\bregimes?\b/i,
  'refusal'     => qr/\brefusals?\b/i,
);
my %AMB = map { $_ => 1 } ('floor/ceiling', 'pinned', 'label', 'image', 'cold/warm', 'land', 'probe',
  'refusal', 'regime', 'substrate', 'scaffold', 'parity', 'instrument', 'arm', 'green/red', 'seam');
my @K1 = sort keys %K1;
my $PH = qr/\[(?:pending|TODO|TBD|to be (?:decided|confirmed))\]|\bTODO:|\bFIXME\b|\bTBD\b|\bfor (?:the maintainer|[A-Z][a-z]+) to (?:confirm|decide|check)\b/;

# ------------------------------------------------------------ the pages
sub not_published { my ($r) = @_; my $f = "$r/tools/public-snapshot.sh"; my @g;
  open my $h, '<', $f or return ();
  local $/; my $s = <$h>; close $h;
  return () unless $s =~ /^NOT_PUBLISHED='(.*?)'/ms;
  for my $g (split /\n/, $1) { next unless length $g; (my $re = quotemeta $g) =~ s/\\\*/.*/g; push @g, qr/^$re$/ }
  return @g }
sub candidates { my ($r) = @_; my @f;
  if (-e "$r/.git") { open my $h, '-|', 'git', '-C', $r, 'ls-files', '-z' or die "git ls-files failed\n";
    local $/ = "\0"; while (my $p = <$h>) { chomp $p; push @f, $p } close $h }
  else { require File::Find; File::Find::find({ no_chdir => 1, wanted => sub {
      return unless -f $_; (my $p = $File::Find::name) =~ s{^\Q$r\E/?}{}; push @f, $p } }, $r) }
  return sort @f }
my $FIXTURES = qr{^(?:test/literate/|tools/literate/experiments/|xforms/data/|xforms/substrate/|web-editor/|test/resource-mirror/|tools/script-pin-check\.xhtml$)};
sub pages { my ($r) = @_; my @np = not_published($r);
  return grep { my $p = $_; $p =~ /\.(?:md|html|xhtml)$/ && $p !~ $FIXTURES && !grep { $p =~ $_ } @np } candidates($r) }

# ------------------------------------------------------------ one page
my @PREFIX;
if (open my $h, '<', "$root/data/audience.tsv") { while (<$h>) { chomp; next if /^#/ || !/\t/; push @PREFIX, [split /\t/, $_, 2] } close $h;
  @PREFIX = sort { length $b->[0] <=> length $a->[0] } @PREFIX }
my %MADE = map { $_ => 1 } qw(hand generated ai-drafted ai-drafted+reviewed);
sub made { my ($t) = @_; my $head = substr($t, 0, 2000);
  return $1 if $head =~ /<!--\s*made:\s*(\S+)\s*-->/i;
  return $1 if $head =~ /<meta\s+name="made"\s+content="([^"]*)"/i;
  return '' }
sub audience { my ($p, $t) = @_; my $head = substr($t, 0, 2000);
  return lc $1 if $head =~ /<!--\s*audience:\s*([a-z]+)/i;
  return lc $1 if $head =~ /<meta\s+name="audience"\s+content="([a-z]+)"/i;
  for (@PREFIX) { return $_->[1] if index($p, $_->[0]) == 0 }
  return 'user' }
# ------------------------------------------------------------ linked numbers
my $URI = qr{rev:[^\s()"<>]*(?:\([^\s()"<>]*\)[^\s()"<>]*)*};
my $PTR = qr{xmlns\(d=urn:cl-xml-vocabularies:decisions\)xpointer\(/d:register/d:row\[\@n='(\d+)'\]\)};
my (%REG, @REFUSED);
sub register_at { my ($sha) = @_; return $REG{$sha} if exists $REG{$sha};
  return $REG{$sha} = undef unless -e "$root/.git";
  my $x = `git -C '$root' show '$sha:docs/decisions/register.xml' 2>/dev/null`;
  return $REG{$sha} = ($? == 0 ? $x : undef) }
sub link_verdict { my ($u, $n) = @_;
  return 'dangling' unless $u =~ m{^rev:([^@/]+)\@([^/]+)/docs/decisions/register\.xml#$PTR$} && $1 eq 'cl-xml-vocabularies' && $3 == $n;
  my $sha = $2; return 'unpinned' unless $sha =~ /^[0-9a-f]{40}$/;
  my $reg = register_at($sha); return 'dangling' unless defined $reg && $reg =~ /(<row n="$n"[\s>][^>]*)/;
  return $1 =~ /\bprivate="yes"/ ? 'private' : undef }
sub linked { my ($p, $t) = @_;
  my $f = sub { my ($u, $x, $n) = @_; my $v = link_verdict($u, $n); return ' ' unless $v;
    push @REFUSED, "$p: decision $n $v"; return " $x " };
  $t =~ s{\[([Dd]ecision (\d+))\]\(($URI)\)}{ $f->($3, $1, $2) }ge;
  $t =~ s{<a\s[^>]*?href="($URI)"[^>]*>\s*([Dd]ecision (\d+))\s*</a>}{ $f->($1, $2, $3) }ge;
  return $t }
sub prose { my ($p, $t) = @_;
  $t = linked($p, $t);
  $t =~ s/<!--.*?-->/ /gs;
  if ($p =~ /html$/) {
    $t =~ s{<(script|style|pre|code)\b.*?</\1>}{ }gis; $t =~ s/<[^>]+>/ /g; }
  else {
    $t =~ s/^(```|~~~).*?^\1[^\n]*$/ /gms;
    $t =~ s/(`+)(?!`).*?(?<!`)\1(?!`)/ /gs; }
  return $t }
sub count_page { my ($r, $p) = @_; my %c;
  open my $f, '<:encoding(UTF-8)', "$r/$p" or return; local $/; my $t = <$f>; close $f;
  $c{audience} = audience($p, $t); $c{made} = made($t); my $s = prose($p, $t);
  my @w = $s =~ /\b[A-Za-z][A-Za-z'-]+\b/g; $c{words} = @w;
  for my $k (@K1) { my $n = () = $s =~ /$K1{$k}/g; $c{"1:$k"} = $n; $c{k1} += $n }
  $c{ph} = () = $s =~ /$PH/g;
  for my $k (keys %K2) { my $n = () = $s =~ /$K2{$k}/g; $c{$AMB{$k} ? 'k2a' : 'k2'} += $n }
  return \%c }

my @pages = pages($root); my %C;
for my $p (@pages) { my $c = count_page($root, $p); $C{$p} = $c if $c }
@pages = grep { $C{$_} } @pages;

if ($mode eq 'ledger') { print "# tools/audience-lint.pl ledger: page<TAB>kind-1 prose hits\n";
  print "$_\t$C{$_}{k1}\n" for @pages; exit 0 }

if ($mode eq 'check') { my %L;
  open my $h, '<', $ledger or die; while (<$h>) { next if /^#/; chomp; my ($p, $n) = split /\t/; $L{$p} = $n } close $h;
  my @grew = grep { $C{$_}{k1} > ($L{$_} // 0) } @pages;
  push @REFUSED, map { "$_: $C{$_}{ph} placeholder(s) on a $C{$_}{audience} page" } grep { $C{$_}{ph} && $C{$_}{audience} =~ /^(?:user|conformance)$/ } @pages;
  if (open my $u, '<', "$root/data/made-unmarked.tsv") { my %U;
    while (<$u>) { next if /^#/; chomp; s/\t.*//; $U{$_} = 1 if length } close $u;
    for my $p (@pages) { my $m = $C{$p}{made};
      if ($m eq '') { push @REFUSED, "$p: no made: marker (hand, generated, ai-drafted or ai-drafted+reviewed)" unless $U{$p} }
      elsif (!$MADE{$m}) { push @REFUSED, "$p: made: $m is not hand, generated, ai-drafted or ai-drafted+reviewed" }
      elsif ($U{$p}) { push @REFUSED, "$p: made: $m, so its line in data/made-unmarked.tsv is stale (take it out)" } } }
  printf "audience-lint check: %d pages, %d within the ledger, %d grew, %d refused (decision links, placeholders, made markers)\n", scalar @pages, @pages - @grew, scalar @grew, scalar @REFUSED;
  printf "  GREW %s: %d kind-1 hit(s), ledger %d\n", $_, $C{$_}{k1}, $L{$_} // 0 for @grew;
  print "  REFUSED $_\n" for @REFUSED;
  exit(@grew || @REFUSED ? 1 : 0) }

my (%T, %A, %pk);
for my $p (@pages) { my $c = $C{$p}; my $a = $c->{audience}; $A{$a}{pages}++;
  for my $k ('words', 'k1', 'k2', 'k2a', map { "1:$_" } @K1) { my $v = $c->{$k} // 0; $T{$k} += $v; $A{$a}{$k} += $v;
    $pk{$k}++ if $v && $k ne 'words' } }
if ($mode eq 'report') {
  print join("\t", 'page', 'audience', 'words', 'k1', 'k2', 'k2a', (map { "1:$_" } @K1), 'placeholder'), "\n";
  for my $p (@pages) { my $c = $C{$p};
    print join("\t", $p, $c->{audience}, map { $c->{$_} // 0 } 'words', 'k1', 'k2', 'k2a', (map { "1:$_" } @K1), 'ph'), "\n" } }
printf "# pages %d, words %d\n", scalar @pages, $T{words} // 0;
printf "# kind 1: %d hits on %d pages; kind 2 core: %d on %d pages; kind 2 ambiguous: %d on %d pages\n",
  $T{k1} // 0, $pk{k1} // 0, $T{k2} // 0, $pk{k2} // 0, $T{k2a} // 0, $pk{k2a} // 0;
printf "# kind 1 by sub-kind: %s\n", join(', ', map { sprintf "%s %d on %d", $_, $T{"1:$_"} // 0, $pk{"1:$_"} // 0 } @K1);
for my $a (sort keys %A) {
  printf "# audience %s: %d pages, kind 1 %d, kind 2 core %d, ambiguous %d\n", $a, $A{$a}{pages}, $A{$a}{k1} // 0, $A{$a}{k2} // 0, $A{$a}{k2a} // 0 }
exit 0;
