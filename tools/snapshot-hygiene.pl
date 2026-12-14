#!/usr/bin/perl
# tools/snapshot-hygiene.pl — the published tree's hygiene scan (internal record of 2026-11-30,
# decision of 2026-11-29): the kinds tools/home-url-scan.sh does not search, any
# finding a refusal.
#
#   perl tools/snapshot-hygiene.pl DIR PRIVATE [ALLOW]
#
#   DIR      a plain tree (every regular file; a file with a NUL in its first
#            8,000 bytes is skipped, as git grep -I does)
#   PRIVATE  the untracked half of the patterns, KIND<TAB>REGEX lines (the
#            machine names, the client names, the account's addresses),
#            kept OUTSIDE every tree, so that no tracked file names them;
#            its path is an argument, never a default
#   ALLOW    default: tools/snapshot-hygiene-allow.txt beside this script
#
# THE KINDS. Generic, written here: home-path (/Users/NAME, /home/NAME),
# lan-host (a host name under .local, .localdomain, .lan or .modem), credential (a
# private key block, the token shapes of AWS, GitHub, Slack, Anthropic,
# OpenAI, Google, an assigned password/secret/key literal). Private: every
# KIND the list names (internal record of 2026-11-29's list: host, client, person) — ALL of
# them searched, whatever their names (internal record of 2026-11-29's hygiene.pl read the
# list's host kind and never searched it: internal record of 2026-11-30 S1). The rows are
# internal record of 2026-11-29's hygiene.pl's and, for the generic kinds, the shapes of
# internal record of 2026-11-29's rows the ports' tools/fresh-snapshot.sh scans with.
#
# THE ALLOWLIST clears a GENERIC hit only: TAB-separated KIND PATH-GLOB
# MATCH-REGEX REASON lines, KIND a generic kind, PATH-GLOB a shell glob on
# the tree-relative path, MATCH-REGEX a regex the whole match must match
# (case-insensitive). An entry naming a private kind (or a kind not here)
# is refused, exit 2: a private finding is never allowed, it is removed.
# An entry that matched nothing is reported (UNUSED), not failed.
#
# OUTPUT. A generic violation is printed FILE:LINE: KIND MATCH; a private
# one is COUNTED only — its kind, files and hits and the files' top
# directories — never its path, line or text (decision of 2026-11-29). Then
#   snapshot-hygiene: K kind(s), H hit(s), A allowed, V violation(s)
# Exit: 0 clean · 1 violations · 2 usage (no tree, no private list, a bad
# allowlist entry).
use strict; use warnings; use File::Find;
my ($dir, $private, $allow) = @ARGV;
my $here = $0 =~ m{^(.*)/[^/]*$} ? $1 : '.';
$allow //= "$here/snapshot-hygiene-allow.txt";
unless (defined $dir && -d $dir && defined $private && -f $private && -r $private) {
  print "usage: snapshot-hygiene.pl DIR PRIVATE [ALLOW] (a tree, and the private pattern list's path)\n"; exit 2 }
$dir =~ s{/+$}{};

my %generic = (
  'home-path'  => [qr{(?:/Users|/home)/(?!(?:Shared|runner|user|username|name|you|me|someone|USER|NAME|\$|\*|\.\.\.)\b)[A-Za-z][A-Za-z0-9._-]*}],
  'lan-host'   => [qr{\b[A-Za-z0-9][A-Za-z0-9-]*\.(?:local|localdomain|lan|modem)\b}],
  'credential' => [qr{-----BEGIN [A-Z ]*PRIVATE KEY-----},
                   qr{\bAKIA[0-9A-Z]{16}\b},
                   qr{\bgh[pousr]_[A-Za-z0-9]{36}\b},
                   qr{\bgithub_pat_[A-Za-z0-9_]{22,}},
                   qr{\bxox[abprs]-[A-Za-z0-9-]{10,}},
                   qr{\bsk-ant-[A-Za-z0-9_-]{20,}},
                   qr{\bsk-[A-Za-z0-9]{32,}\b},
                   qr{\bAIza[0-9A-Za-z_-]{35}\b},
                   qr{(?i:\b(?:password|passwd|secret|api[_-]?key|access[_-]?token|auth[_-]?token)\b\s*[:=]\s*["'][^"'\s]{12,}["'])}],
);
my %private;
open my $pf, '<', $private or do { print "snapshot-hygiene: cannot read the private list\n"; exit 2 };
while (<$pf>) { chomp; next if /^\s*(#|$)/; my ($k, $re) = split /\t/, $_, 2;
  unless (defined $re && $k =~ /^[a-z][a-z-]*$/) { print "snapshot-hygiene: a private list line is not KIND<TAB>REGEX (line $.)\n"; exit 2 }
  my $q = eval { qr/$re/i }; unless ($q) { print "snapshot-hygiene: a private pattern does not compile (line $.)\n"; exit 2 }
  push @{$private{"private:$k"}}, $q }
close $pf;
my @kinds = ((sort keys %generic), (sort keys %private));
my %pat = (%generic, %private);

my @allow;
if (-f $allow) { open my $af, '<', $allow or die; while (<$af>) { chomp; next if /^\s*(#|$)/;
  my ($k, $glob, $re, $why) = split /\t/;
  unless (defined $why && $generic{$k}) { print "snapshot-hygiene: $allow line $.: KIND must be one of ", join(', ', sort keys %generic), " (a private finding is never allowed) and the line KIND<TAB>PATH-GLOB<TAB>MATCH-REGEX<TAB>REASON\n"; exit 2 }
  (my $g = quotemeta $glob) =~ s/\\\*/.*/g; $g =~ s/\\\?/./g;
  push @allow, { kind => $k, path => qr/^$g$/, match => qr/^(?:$re)$/i, used => 0, line => $. } } close $af }

my @files; find({ no_chdir => 1, wanted => sub { push @files, $File::Find::name if -f $_ && !-l $_ } }, $dir);
my ($hits, $allowed, $viol, $scanned) = (0, 0, 0, 0); my (%pf, %ph, %ptop);
for my $f (sort @files) {
  (my $rel = $f) =~ s{^\Q$dir\E/}{}; next if $rel =~ m{^\.git/};
  open my $fh, '<:raw', $f or next; local $/; my $s = <$fh>; close $fh;
  next if index(substr($s, 0, 8000), "\0") >= 0; $scanned++;
  for my $k (@kinds) { my %seen_file;
    for my $re (@{$pat{$k}}) {
      while ($s =~ /$re/g) { my ($m, $at) = ($&, $-[0]); $hits++;
        if ($k =~ /^private:/) { $viol++; $ph{$k}++; $pf{$k}{$rel} = 1; my ($t) = $rel =~ m{^([^/]+)/} ? ($1) : ('.'); $ptop{$k}{"$t/"}{$rel} = 1; next }
        my ($a) = grep { $_->{kind} eq $k && $rel =~ $_->{path} && $m =~ $_->{match} } @allow;
        if ($a) { $a->{used}++; $allowed++; next }
        $viol++; my $line = 1 + (substr($s, 0, $at) =~ tr/\n//); print "$rel:$line: $k $m\n" } } } }
for my $k (sort keys %ph) {
  my %t = %{$ptop{$k}}; printf "%s: %d hit(s) in %d file(s) — where: %s (counts only)\n", $k, $ph{$k}, scalar(keys %{$pf{$k}}),
    join(', ', map { "$_ " . scalar(keys %{$t{$_}}) } sort keys %t) }
for my $a (grep { !$_->{used} } @allow) { print "UNUSED allowlist entry, line $a->{line}: $a->{kind}\n" }
printf "snapshot-hygiene: %d file(s), %d kind(s) (%s), %d hit(s), %d allowed, %d violation(s)\n",
  $scanned, scalar(@kinds), join(' ', @kinds), $hits, $allowed, $viol;
exit($viol ? 1 : 0);
