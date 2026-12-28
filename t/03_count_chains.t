# Go::CountLiberties::CountChains must find the same maximums as
# Go::CountLiberties, as used by count_liberties --count_chains

use strict;
use warnings;

use Test::More tests => 40;
use Go::CountLiberties;

# Add board columns until all columns are the same as for an earlier width.
# Returns the counter, that earlier width, and for each width the maximum and a
# string that identifies all columns
sub run_until_repeat {
    my ($height, $nr_threads) = @_;
    my $counter = Go::CountLiberties::CountChains->new($height, $nr_threads);
    my (@maximums, @column_sets, %width_of_set);
    while (1) {
        $counter->add_board_column;
        push @maximums, $counter->maximum;
        push @column_sets, join(" ", $counter->signature, $counter->nr_entries);
        my $repeated_width = $width_of_set{$column_sets[-1]};
        return $counter, $repeated_width, \@maximums, \@column_sets if $repeated_width;
        $width_of_set{$column_sets[-1]} = @column_sets;
    }
}

sub all_columns {
    my ($counter) = @_;
    return join("", map {
        pack("V", $counter->nr_entries($_)) . $counter->raw_class_bits($_)
    } grep $counter->valid_class($_), 0..$counter->nr_classes-1);
}

for my $height (1..12) {
    my ($counter, $repeated_width, $maximums, $column_sets) = run_until_repeat($height, 1);

    my $count_liberties = Go::CountLiberties->new($height, 1);
    my @expected_maximums;
    for my $column_nr (0..$#$maximums) {
        $count_liberties->run_round($column_nr, $_) for 0..$height-1;
        push @expected_maximums, $count_liberties->maximum;
    }
    is_deeply($maximums, \@expected_maximums, "Same maximums at height $height");

    my (undef, undef, undef, $column_sets_3_threads) = run_until_repeat($height, 3);
    is_deeply($column_sets_3_threads, $column_sets, "Same columns with 3 threads at height $height");

    # Same signature really means the same columns
    my $columns = all_columns($counter);
    $counter->clear;
    $counter->add_board_column for 1..$repeated_width;
    ok(all_columns($counter) eq $columns, "Complete set repeats at height $height");
}

is(eval { Go::CountLiberties::CountChains->new(0) }, undef, "Height 0 is refused");
like($@, qr/Height must be between/, "Height error message");
is(eval { Go::CountLiberties::CountChains->new(5, 0) }, undef, "0 threads is refused");
like($@, qr/Need at least 1 thread/, "Threads error message");
