#!/usr/bin/env perl

use strict;
use warnings;
use 5.025;

use File::Spec::Functions; # catdir, catfile
use Fcntl qw(SEEK_SET);
use English; # ERRNO, CHILD_ERROR
use Scalar::Util qw(looks_like_number);

my $year = 2026;
my $cookie_file = catfile($ENV{XDG_CONFIG_HOME}, 'keys', 'aoc2.txt');

my %options =
    ( source => \&source,
        initial => \&initial,
        more_a => \&more_a,
        more_b => \&more_b,
    );

if (2 == @ARGV and exists $options{$ARGV[0]} and looks_like_number($ARGV[1])) {
    $options{$ARGV[0]}->($ARGV[1]);
} elsif (2 == @ARGV and looks_like_number($ARGV[0]) and exists $options{$ARGV[1]}) {
    $options{$ARGV[1]}->($ARGV[0]);
} else {
    die <<~'EOF';
        Expected two unordered arguments: the subcommand (one of `source`, `initial`, `more_a`, `more_b`) and the day to generate.
        EOF
}

exit;

# main functions

# confusing, because the "source" file is the destination
sub source {
    my ($day) = @_;
    my $padded_day = sprintf '%02u', $day;

    my $source_file = catfile($year, "Day$padded_day.hs");

    print "[ Generating source file: $source_file ]", "\n";

    die 'File already exists.' if -e $source_file;

    {
        use autodie qw(:file);

        open my $source, '>', $source_file;
        print { $source } s/XY/$padded_day/rg while <DATA>;
        close $source;
    }
}

sub initial {
    my ($day) = @_;
    my $padded_day = sprintf '%02u', $day;

    my $input_url = "https://adventofcode.com/$year/day/$day/input";
    my $input_file = catfile('data', $year, "day$padded_day.txt");

    print "[ Retrieving input file: $input_file ]", "\n";

    if (-e $input_file) {
        use autodie qw(sleep);
        print 'Input file already exists! Waiting five seconds...', "\n";
        sleep 5;
    }

    my $first_line;
    {
        use autodie qw(:file seek);

        open my $fh, '+>', undef;

        print "\n"; # padding around curl progress
        curl($fh, $input_url, '--cookie', $cookie_file, '--progress-bar', '--compressed');
        print "\n";

        seek $fh, 0, SEEK_SET;

        write_file($input_file, $day, '?', '?', ($first_line = <$fh>), $fh);

        close $fh;
    }
    chomp $first_line;

    guess_special_response($first_line);

    print 'First line looks like:', "\n";
    print sprintf('%.70s', $first_line), "\n";
    print "\n";

    more_a($day);
}

sub more_a {
    my ($day) = @_;
    return more('part A', $day);
}
sub more_b {
    my ($day) = @_;
    return more(undef, $day);
}

sub more {
    my ($is_part_a, $day) = @_;
    my $part = $is_part_a ? 'A' : 'B';
    my $padded_day = sprintf '%02u', $day;

    my $testdir = catdir('data', $year, "day$padded_day");

    print "[ Generating part $part test cases: $testdir ]", "\n";

    die "Can't mkdir('$testdir'): $ERRNO" unless mkdir $testdir or $ERRNO{EEXIST};

    my @files = list_files($testdir);
    my @in_use = map { 0+ $_ } map { /\d+/g } @files;
    my $next_up = sprintf '%02u', @in_use ? 1 + max(@in_use) : 1;
    my $testfile = catfile($testdir, "$next_up.txt");

    die "Tried to prepare input file `$testfile`, but it already exists"
        if -e $testfile;

    print "Test case input: ($testfile)", "\n";

    my $input = '';
    $input .= $_ while defined ($_ = prompt());

    die 'Empty test case input, cancelling' unless $input;

    print "Test case answer: ($testfile)", "\n";

    my $answer = prompt();
    unless ($answer) {
        print 'Empty test case answer, assuming unknown', "\n";
        $answer = '?';
    }
    chomp $answer;

    if ($is_part_a) {
        write_file($testfile, $day, $answer, undef, $input);
    } else {
        write_file($testfile, $day, undef, $answer, $input);
    }
}

# helpers

sub curl {
    my ($fh, @args) = @_;

    # note that using a lexical binding doesn't help here, because system spawns a subprocess. so instead we duplicate, redirect, and restore STDOUT

    use autodie qw(:file);

    open my $saved_stdout, '>&', \*STDOUT;

    open STDOUT, '>&', $fh;
    system_safe('curl', @args);
    open STDOUT, '>&', $saved_stdout;

    close $saved_stdout;

    return;
}

sub system_safe {
    my ($program, @args) = @_;

    system $program, @args;
    if ($CHILD_ERROR == -1) {
        die "Failed to execute $program.";
    } elsif ($CHILD_ERROR & 0x7F) {
        die sprintf "$program died with signal %d", $CHILD_ERROR & 0x7F;
    } elsif ($CHILD_ERROR >> 8) {
        die sprintf "$program exited with nonzero value %d", $CHILD_ERROR >> 8;
    }
}


sub guess_special_response {
    my ($first_line) = @_;

    print <<~"EOF" if $first_line =~ 'log in';
        It looks like we didn't successfully get this puzzle's input: The cookie in the cookie file ($cookie_file) might've expired. If it has:
            1) Pull up the website on Firefox (any page will do, not just a solution) and switch to the Developer Tools' "Storage" tab.
            2) Copy the timestamp and run `date +%s -d` on it: This goes in the fifth field of the cookie file.
            3) Copy the cookie itself (the content after `session=`) into the seventh (final) field.

        EOF
    print <<~"EOF" if $first_line =~ 'repeatedly request';
        It looks like this puzzle isn't yet available.

        EOF
}

sub list_files {
    my ($dir) = @_;
    use autodie qw(:filesys);
    opendir(my $dh, $dir);
    my @files = grep { -f catfile($dir, $_) } readdir $dh;
    closedir $dh;
    return @files;
}

sub max {
    my ($head, @tail) = @_;
    die "Can't call `max` on an empty list\n" unless defined $head;
    for (@tail) {
        $head = $_ if $_ > $head;
    }
    return $head;
}

sub prompt {
    my $line = <STDIN>;

    if (!defined $line) {
        STDIN->clearerr unless STDIN->error; # clear EOF
        print "\n";
        return;
    } elsif (not ($line =~ /\S/)) {
        print "\n" unless $line =~ /\n$/; # probably never runs
        return;
    } else {
        print "\n" unless $line =~ /\n$/; # probably never runs
        return $line;
    }
}

sub write_file {
    my ($path, $day, $answer_a, $answer_b, @contents) = @_;
    $answer_a //= '-';
    $answer_b //= '-';

    use autodie qw(:file);

    open my $fh, '>', $path;
    print { $fh } "[ $year-$day , $answer_a , $answer_b ]", "\n";

    for (@contents) {
        if ('' eq ref) {
            print { $fh } $_;
        } elsif ('GLOB' eq ref) {
            my $from = $_;
            print { $fh } $_ while <$from>;
        } else {
            die "No idea what `$_` is, but it's neither a scalar nor a glob.";
        }
    }

    close $fh;
}

__DATA__
module DayXY (dayXY) where

import Common

{- import Data.List qualified as L -}
{- import Data.List.NonEmpty qualified as NE -}
{- import Debug.Trace qualified as Debug -}
import Parser qualified as P

dayXY' :: Solution
dayXY' = ParseArr parser >>> Fan solveA solveB >>> pipelinedShow
  where
    -- solveA :: String :~> String
    solveA = Arr $ id
    -- solveB :: String :~> ()
    solveB = Arr $ const ()

dayXY :: String -> IO ()
dayXY contents = do
    typicalMain dayXY' contents

parser :: P.Parser Maybe String
parser = P.complete
