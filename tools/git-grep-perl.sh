#!/bin/sh
# tools/git-grep-perl.sh — a git for tools/home-url-scan.sh (its HOME_URL_GIT)
# on a host whose git has no PCRE: `git grep --no-index -P' answered by perl,
# whose regexes are the ones PCRE emulates (internal record of 2026-11-22, decision of 2026-11-21; the form
# internal record of 2026-11-21 measured outside the tree).
#
#   git-grep-perl.sh grep --no-index [-I] [-n] [-o] [-i] [-q] -P PATTERN -- PATH...
#   git-grep-perl.sh ARGS...        # anything else: the real git, unchanged
#
# Output as git grep's -n -o: PATH:LINE:MATCH, one line per match, PATH
# relative as given (a leading ./ dropped), files in sorted order. -I skips a
# file with a NUL in its first 8,000 bytes (git's binary test); symbolic links
# are not followed. Exit as git grep's: 0 a match, 1 none, 2 could not search
# (an option this does not know, a grep without --no-index, a pattern perl
# rejects). The perl is $SNAPSHOT_PERL, else perl.
#
# tools/public-snapshot.sh is its caller: when the scan SKIPs (exit 4, no
# PCRE), the builder runs it again with HOME_URL_GIT set to this file.
case "$1" in grep) ;; *) exec git "$@" ;; esac
shift
case " $* " in *" --no-index "*) ;; *) echo "git-grep-perl: only a --no-index grep" >&2; exit 2 ;; esac
exec "${SNAPSHOT_PERL:-perl}" -e '
  use strict; use File::Find;
  my (%f, $pat, @paths); my $seen_dd = 0;
  while (@ARGV) { my $a = shift @ARGV;
    if ($seen_dd) { push @paths, $a; next }
    if ($a eq "--") { $seen_dd = 1; next }
    if ($a eq "-P") { $pat = shift @ARGV; next }
    if ($a =~ /^-([Inoiq])$/) { $f{$1} = 1; next }
    next if $a eq "--no-index";
    print STDERR "git-grep-perl: unknown option $a\n"; exit 2 }
  defined $pat or do { print STDERR "git-grep-perl: no -P pattern\n"; exit 2 };
  my $re = eval { $f{i} ? qr/$pat/i : qr/$pat/ }
    or do { print STDERR "git-grep-perl: perl rejects the pattern: $@"; exit 2 };
  my @files;
  find({ no_chdir => 1, wanted => sub { push @files, $File::Find::name if -f $_ && !-l $_ } }, @paths);
  my $any = 0;
  for my $p (sort @files) {
    open(my $fh, "<:raw", $p) or next;
    local $/; my $s = <$fh>; close $fh;
    next if $f{I} && index(substr($s, 0, 8000), "\0") >= 0;
    (my $rel = $p) =~ s{^\./}{};
    my $n = 0;
    for my $line (split /\n/, $s, -1) { $n++;
      while ($line =~ /$re/g) { $any = 1;
        exit 0 if $f{q};
        print "$rel:$n:$&\n" } } }
  exit($any ? 0 : 1);
' -- "$@"
