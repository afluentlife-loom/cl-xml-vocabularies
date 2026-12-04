#!/usr/bin/perl
# tools/quicklisp-pin.pl — the gate's third-party dependencies at the
# Quicklisp dist README promises, pinned (internal record plan-0661, decision 1125).
#
#   perl tools/quicklisp-pin.pl make  WALK DIST [SOURCES]  > data/quicklisp-pin.sexp
#   perl tools/quicklisp-pin.pl remap PIN DIST < DIRS      > DIRS'
#   perl tools/quicklisp-pin.pl check PIN WALK
#
# WHY. The gate's dependency mirror is what ASDF resolved on the machine that
# synced it (tools/remote-gate.sh, SHIP THE CLOSURE): Ultralisp builds, a
# qlot cache of an older Quicklisp dist, local checkouts — not the libraries
# README tells a reader to get from Quicklisp (internal record plan-0661 S1: of the 64
# Ultralisp and qlot directories, 26 were another release). The pin names
# ONE dist and version and, for every third-party project the gate needs,
# its release there; the mirror is then made of those releases and nothing
# else.
#
# DIST is a Quicklisp dist directory (~/quicklisp/dists/quicklisp): its
# distinfo.txt, releases.txt and systems.txt, and the releases Quicklisp
# installed, software/PREFIX beside archives/PREFIX.tgz. A release is taken
# only when its archive's md5 is the dist's (Quicklisp's own check when it
# installs; it holds for a release that writes into its directory when
# built, as cl-unicode does, where the files' content-sha1 does not).
#
# make: WALK is a closure walk's output (SYS NAME DIR and EDGE FROM TO lines;
#   internal record plan-0661 (instruments/closure.lisp)). A system is
#   THIRD-PARTY when the dist's systems.txt names it and SOURCES (default
#   the maintainer's libraries, lwcells and the gate-only projects, below)
#   does not; the pin is every release the third-party systems required by
#   the others need, the dist's own dependency columns followed to a
#   fixpoint. Refuses (exit 1) a SOURCES name that is a pinned system file:
#   the remap could not tell the two apart.
# remap: DIRS, one source directory per line (tools/remote-gate.sh's
#   closure), become the directories to ship: each directory holding an .asd
#   file a pinned release names is dropped, and the directory of each system
#   file a pinned release names, under its DIST/software/PREFIX/, is added (not
#   of an .asd the release merely bundles). Refuses
#   (exit 1) a dist that is not the pin's name and version, and any pinned
#   release not installed there with the dist's md5 — listing, for each,
#   the project, its URL and its size, the bytes a fetch would take.
# check: every third-party system of WALK resolves under
#   /dists/DIST/software/PREFIX/ of its pinned release; exit 1 naming each
#   one that does not.
use strict; use warnings; use Digest::MD5;
my $mode = shift @ARGV // '';
my @DEFAULT_SOURCES = qw(heddle cl-xml-xmlns cl-xmlns-xlink cl-xmlns-xhtml5 cl-xmlns-mathml cl-xmlns-svg lwcells ai-interact-mcp cl-mcp);

sub read_dist { my ($dist) = @_; my (%info, %rel, %sys);
  open my $i, '<', "$dist/distinfo.txt" or die "no $dist/distinfo.txt\n";
  while (<$i>) { $info{$1} = $2 if /^([a-z-]+): (\S+)/ } close $i;
  open my $r, '<', "$dist/releases.txt" or die "no $dist/releases.txt\n";
  while (<$r>) { next if /^#/; chomp; my ($p, $url, $size, $md5, $sha, $prefix, @asd) = split / /;
    $rel{$p} = { url => $url, size => $size, md5 => $md5, sha => $sha, prefix => $prefix, files => [@asd] } } close $r;
  open my $s, '<', "$dist/systems.txt" or die "no $dist/systems.txt\n";
  while (<$s>) { next if /^#/; chomp; my ($p, $file, $name, @deps) = split / /; $sys{$name} = { project => $p, deps => [@deps] } } close $s;
  return (\%info, \%rel, \%sys) }
sub qs { my ($s) = @_; $s =~ s/(["\\])/\\$1/g; return "\"$s\"" }
# The pin, read back: a small reader for the one shape make writes.
sub read_pin { my ($f) = @_; open my $h, '<', $f or die "no pin $f\n"; local $/; my $t = <$h>; close $h;
  $t =~ s/;[^\n]*//g; my %pin;
  ($pin{dist}) = $t =~ /:dist\s+"([^"]+)"/; ($pin{version}) = $t =~ /:version\s+"([^"]+)"/;
  my ($sl) = $t =~ /:sources\s+\(([^)]*)\)/; $pin{sources} = [defined $sl ? $sl =~ /"([^"]+)"/g : ()];
  while ($t =~ /\(:project\s+"([^"]+)"\s+:prefix\s+"([^"]+)"\s+:url\s+"([^"]+)"\s+:size\s+(\d+)\s+:md5\s+"([0-9a-f]+)"\s+:content-sha1\s+"([0-9a-f]+)"\s+:system-files\s+\(([^)]*)\)\s+:systems\s+\(([^)]*)\)\)/g) {
    my @c = ($1, $2, $3, $4, $5, $6, $7, $8);
    push @{$pin{releases}}, { project => $c[0], prefix => $c[1], url => $c[2], size => $c[3], md5 => $c[4], sha => $c[5],
      files => [$c[6] =~ /"([^"]+)"/g], systems => [$c[7] =~ /"([^"]+)"/g] } }
  die "pin $f: no :dist, :version or release\n" unless $pin{dist} && $pin{version} && $pin{releases};
  return \%pin }
sub md5_of { my ($f) = @_; open my $h, '<:raw', $f or return ''; my $m = Digest::MD5->new->addfile($h)->hexdigest; close $h; return $m }

if ($mode eq 'make') {
  my ($walk, $dist, $sources) = @ARGV; die "usage: quicklisp-pin.pl make WALK DIST [SOURCES]\n" unless $walk && $dist;
  my @src = $sources ? split(/,/, $sources) : @DEFAULT_SOURCES; my %src = map { $_ => 1 } @src;
  my ($info, $rel, $sys) = read_dist($dist);
  my (%dir, %edges); open my $w, '<', $walk or die; while (<$w>) {
    $dir{$1} = $2 if /^SYS (\S+) (\S+)/; push @{$edges{$1}}, $2 if /^EDGE (\S+) (\S+)/ } close $w;
  my $third = sub { my ($n) = @_; return $sys->{$n} && !$src{$n} && !$src{(split m{/}, $n)[0]} };
  my @front; for my $n (keys %dir) { next if $third->($n); for my $d (@{$edges{$n} || []}) { push @front, $d if $third->($d) } }
  my %need; while (my $n = shift @front) { next if $need{$n}++;
    for my $d (@{$sys->{$n}{deps} || []}) { push @front, $d if $third->($d) && !$need{$d} } }
  my %proj; push @{$proj{$sys->{$_}{project}}}, $_ for keys %need;
  my %files; for my $p (keys %proj) { $files{(m{([^/]+)$})[0]} = $p for @{$rel->{$p}{files}} }
  my @clash = grep { $files{"$_.asd"} } @src;
  if (@clash) { print STDERR "quicklisp-pin: a non-Quicklisp source has the name of a pinned system file: @clash\n"; exit 1 }
  print ";; data/quicklisp-pin.sexp — the Quicklisp dist and release of every third-party\n";
  print ";; project the gate needs (plan-0661, decision 1125). Made by\n";
  print ";; tools/quicklisp-pin.pl make from a closure walk and the dist; read by its\n";
  print ";; remap (tools/remote-gate.sh's mirror) and by the dependency-pins label.\n";
  print ";; :sources are the projects that do not come from Quicklisp (README names\n";
  print ";; where each does).\n";
  printf "(:dist %s :version %s\n :sources (%s)\n :releases\n (", qs($info->{name}), qs($info->{version}), join(' ', map { qs($_) } @src);
  my $first = 1;
  for my $p (sort keys %proj) { my $r = $rel->{$p};
    printf "%s(:project %s :prefix %s :url %s :size %d :md5 %s :content-sha1 %s :system-files (%s) :systems (%s))",
      ($first ? '' : "\n  "), qs($p), qs($r->{prefix}), qs($r->{url}), $r->{size}, qs($r->{md5}), qs($r->{sha}),
      join(' ', map { qs($_) } @{$r->{files}}), join(' ', map { qs($_) } sort @{$proj{$p}}); $first = 0 }
  print "))\n";
} elsif ($mode eq 'remap') {
  my ($pinf, $dist) = @ARGV; die "usage: quicklisp-pin.pl remap PIN DIST < DIRS\n" unless $pinf && $dist;
  my $pin = read_pin($pinf); my ($info, $drel) = read_dist($dist);
  if (($info->{name} // '') ne $pin->{dist} || ($info->{version} // '') ne $pin->{version}) {
    printf STDERR "quicklisp-pin: REFUSING — the dist at %s is %s %s, the pin is %s %s\n", $dist, $info->{name} // '?', $info->{version} // '?', $pin->{dist}, $pin->{version}; exit 1 }
  my (%pinned_file, @missing, $bytes); $pinned_file{(m{([^/]+)$})[0]} = 1 for map { @{$_->{files}} } @{$pin->{releases}};
  for my $r (@{$pin->{releases}}) {
    my $d = "$dist/software/$r->{prefix}"; my $a = "$dist/archives/$r->{prefix}.tgz";
    unless (-d $d && -f $a && md5_of($a) eq $r->{md5}) { push @missing, $r; $bytes += $r->{size} } }
  if (@missing) {
    printf STDERR "quicklisp-pin: REFUSING — %d of %d pinned releases are not installed in %s with the dist's md5; to fetch (%d bytes):\n",
      scalar(@missing), scalar(@{$pin->{releases}}), $dist, $bytes;
    printf STDERR "  %s\t%s\t%d\n", $_->{project}, $_->{url}, $_->{size} for @missing; exit 1 }
  my %source = map { $_ => 1 } @{$pin->{sources}};
  my %dist_file; for my $r (values %$drel) { $dist_file{(m{([^/]+)$})[0]} = 1 for @{$r->{files}} }
  my ($kept, $dropped, $unneeded) = (0, 0, 0);
  while (my $d = <STDIN>) { chomp $d; next if $d eq '';
    (my $dd = $d) =~ s{/*$}{}; my @asd = map { m{([^/]+)$} } glob("$dd/*.asd");
    if (grep { $pinned_file{$_} } @asd) { $dropped++; next }
    # a Quicklisp project's directory the pin does not need (an Ultralisp
    # build's own dependency): dropped too, unless a :sources project of
    # that name (the sibling cl-svg beside Quicklisp's unrelated cl-svg, until decision
    # 1154 renamed it cl-xmlns-svg)
    if (grep { $dist_file{$_} && !$source{(/^(.*)\.asd$/)[0]} } @asd) { $unneeded++; next }
    print "$dd/\n"; $kept++ }
  my $added = 0;
  # The directories of the system files the dist names, as Quicklisp itself
  # indexes a release: not every .asd under it. iterate's release bundles copies
  # of other projects (ext/trivial-backtrace/), and, listed before
  # trivial-backtrace's own release, its copy was the one a gate loaded
  # (internal record plan-0741 S4).
  for my $r (@{$pin->{releases}}) { my %seen;
    for my $f (@{$r->{files}}) { my $asd = "$dist/software/$r->{prefix}/$f";
      unless (-f $asd) { print STDERR "quicklisp-pin: REFUSING — $r->{prefix} has no $f, which the pin names\n"; exit 1 }
      (my $p = $asd) =~ s{[^/]*$}{}; unless ($seen{$p}++) { print "$p\n"; $added++ } } }
  printf STDERR "quicklisp-pin: %s %s — %d directories kept, %d replaced and %d no longer needed, by %d releases (%d directories)\n",
    $pin->{dist}, $pin->{version}, $kept, $dropped, $unneeded, scalar(@{$pin->{releases}}), $added;
} elsif ($mode eq 'check') {
  my ($pinf, $walk) = @ARGV; die "usage: quicklisp-pin.pl check PIN WALK\n" unless $pinf && $walk;
  my $pin = read_pin($pinf); my %of; for my $r (@{$pin->{releases}}) { $of{$_} = $r for @{$r->{systems}} }
  my ($in, @out) = (0);
  open my $w, '<', $walk or die; while (<$w>) { next unless /^SYS (\S+) (\S+)/; my ($n, $d) = ($1, $2); my $r = $of{$n} or next;
    if (index($d, "/dists/$pin->{dist}/software/$r->{prefix}/") >= 0) { $in++ } else { push @out, "$n\t$d\t(pinned $r->{prefix})" } } close $w;
  printf "quicklisp-pin check: %d pinned system(s) from their release, %d from elsewhere\n", $in, scalar @out;
  print "  $_\n" for @out; exit(@out ? 1 : 0);
} else { die "usage: quicklisp-pin.pl make WALK DIST [SOURCES] | remap PIN DIST < DIRS | check PIN WALK\n" }
