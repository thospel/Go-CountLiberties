# Runs restricted to given points, as done by count_liberties --solution

use strict;
use warnings;

use Test::More tests => 4;
use Go::CountLiberties;

# A restriction is [column, step in the column, value]. Step 0 is the top row,
# 1 the bottom row, 2 the second row, and so on. Value 1 is a stone, -1 an
# empty point. Points in @$ask get recorded, so the values that the found group
# has on them are returned.
sub run {
    my ($counter, $restrictions, $ask) = @_;
    $counter->clear_filter;
    $counter->filter(@$_) for @$restrictions;
    $counter->record(@$_) for @$ask;
    $counter->record_sort;
  RUN:
    for my $x (0..$counter->target_width-1) {
        for my $y (0..$counter->height-1) {
            $counter->run_round($x, $y);
            last RUN if $counter->no_entries;
        }
    }
    my $max = $counter->no_solution ? undef : $counter->maximum;
    my @found = map {[@$_]} $counter->records;
    $counter->clear;
    return $max, @found;
}

# On 8x8 there are maximum groups (38 liberties) with these points for which an
# equally good column exists that can not be completed with the same points
my $counter = Go::CountLiberties->new(8, 1);
my @corners = ([0,0,-1], [0,1,-1]);
my @points  = ([6,0,1], [1,2,1], [4,7,-1]);

# The first run also sets the cutoffs used by the later runs
my ($max) = run($counter, \@corners, []);
is($max, 38, "Maximum on 8x8");
($max, my $found) = run($counter, [@corners, @points], [[2,2]]);
is($max, 38, "Maximum with required points");
$counter->strict(1);
($max) = run($counter, [@corners, @points, $found], []);
is($max, 38, "Strict dropping keeps the maximum");

# A stone, an empty column and another stone can never be connected
($max) = run($counter,
             [[0,2,1], (map [1,$_,-1], 0..7), [2,2,1]], []);
is($max, undef, "Impossible points give no solution");
