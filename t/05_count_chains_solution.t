# Boards made by count_liberties --count_chains --solution

use strict;
use warnings;

use Test::More tests => 108;
use FindBin qw($Bin);
use File::Temp qw(tempdir);
use Go::CountLiberties;

# Returns the exit code and everything count_liberties prints
sub count_liberties {
    my ($wrong_boards, @arguments) = @_;
    local $ENV{PERL5LIB} = join(":", $Bin, @INC);
    local $ENV{WRONG_BOARDS} = $wrong_boards;
    my @load = defined $wrong_boards ? "-MWrongBoards" : ();
    my $output = `$^X @load $Bin/../bin/count_liberties --norestart --count_chains --solution @arguments 2>&1`;
    return $? >> 8, $output;
}

# Number of groups and liberties. $board is a reference to an array with for each
# board column a number with a bit for each stone
sub groups_and_liberties {
    my ($height, $board) = @_;
    my (%stones, %liberties);
    for my $x (0..$#$board) {
        $board->[$x] >> $_ & 1 && ($stones{"$x,$_"} = 1) for 0..$height-1;
    }
    my $nr_groups = 0;
    while (my ($first) = sort keys %stones) {
        ++$nr_groups;
        my @connected = $first;
        delete $stones{$first};
        while (defined(my $stone = pop @connected)) {
            my ($x, $y) = split /,/, $stone;
            for my $neighbour ([$x-1, $y], [$x+1, $y], [$x, $y-1], [$x, $y+1]) {
                my ($x1, $y1) = @$neighbour;
                next if $x1 < 0 || $x1 > $#$board || $y1 < 0 || $y1 >= $height;
                if ($board->[$x1] >> $y1 & 1) {
                    push @connected, "$x1,$y1" if delete $stones{"$x1,$y1"};
                } else {
                    $liberties{"$x1,$y1"} = 1;
                }
            }
        }
    }
    return $nr_groups, scalar keys %liberties;
}

# Search the boards of width 1 to $width
sub find_boards {
    my ($counter, $width) = @_;
    $counter->start_boards(1..$width);
    while ($width) {
        --$width;
        $counter->go_back_board_column == $width || die "Search is not at width $width";
    }
    return $counter->boards;
}

my $directory = tempdir(CLEANUP => 1);
my $max_width = 20;
for my $height (1..12) {
    my $counter = Go::CountLiberties::CountChains->new($height, 3);
    my (@maximums, @boards);
    # Dropping fewer columns must also find all boards, here with the columns saved
    # in memory
    for my $extra_liberties (0, 1) {
        $counter->extra_liberties($extra_liberties);
        $counter->save_for_boards($extra_liberties ? "" : $directory, $max_width, @maximums);
        for my $width (1..$max_width) {
            $counter->add_board_column;
            push @maximums, $counter->maximum if !$extra_liberties;
        }
        # The columns of all these heights repeat early enough
        cmp_ok($counter->repeated_width, ">", 0,
               "Width $max_width of height $height is not calculated, $extra_liberties extra liberties");
        my @wrong;
        my @found = find_boards($counter, $max_width);
        for my $width (1..$max_width) {
            my ($is_one_group, @board) = @{$found[$width-1]};
            my ($nr_groups, $nr_liberties) = groups_and_liberties($height, \@board);
            push @wrong, "width $width: $nr_groups groups, $nr_liberties liberties" if
                !$is_one_group || $nr_groups != 1 || @board != $width ||
                $nr_liberties != $maximums[$width-1];
        }
        is("@wrong", "", "Boards of height $height, $extra_liberties extra liberties");
    }
    # Without saving anything every width is calculated
    $counter->clear;
    $counter->extra_liberties(0);
    my (@calculated, $nr_repeated);
    for (1..$max_width) {
        $counter->add_board_column;
        push @calculated, $counter->maximum;
        ++$nr_repeated if $counter->repeated_width;
    }
    is($nr_repeated, undef, "All widths of height $height are calculated");
    is("@maximums", "@calculated", "Repeated columns have the right maximums for height $height");
    # Wanted liberties that do not repeat
    ++$maximums[-1];
    $counter->clear;
    $counter->save_for_boards("", $max_width, @maximums);
    $counter->add_board_column for 1..$max_width;
    is($counter->repeated_width, 0, "Width $max_width of height $height is calculated if its wanted liberties do not repeat");
    # Same result with another number of threads
    if ($height % 4 == 0) {
        my @found;
        for my $nr_threads (1, 4) {
            $counter = Go::CountLiberties::CountChains->new($height, $nr_threads);
            $counter->save_for_boards($directory, $height);
            $counter->add_board_column for 1..$height;
            push @found, [find_boards($counter, $height)];
        }
        is_deeply($found[1], $found[0], "Threads do not influence boards of height $height");
    }
}
is_deeply([glob("$directory/*")], [], "No files are left in the directory");

my $counter = Go::CountLiberties::CountChains->new(5);
is(eval { $counter->save_for_boards("$directory/missing", 5); 1 }, undef, "Directory must exist");
like($@, qr{Could not create a file in directory '\Q$directory\E/missing'}, "Directory error message");

my ($exit_code, $output) = count_liberties(undef, "--solution_directory", $directory, 5, 7);
is($exit_code, 0, "count_liberties makes boards");
is(() = $output =~ /^Solution \d+x\d+: \d+ liberties$/mg, 5+6+7, "A board for every width");

for my $generalize ("--generalize", "--nogeneralize") {
    ($exit_code, $output) = count_liberties(undef, "--solution_directory ''", $generalize, 16);
    is($exit_code, 0, "count_liberties makes boards of height 16 with $generalize");
    is(() = $output =~ /General rule/g, $generalize eq "--generalize" ? 1 : 0, "Rule with $generalize");
    is(() = $output =~ /^Solution \d+x16: \d+ liberties$/mg, 16, "A board for every width");
}

# This is the lowest height above 12 where the columns repeat early enough to not
# calculate all widths. It takes about 10 seconds
($exit_code, $output) = count_liberties(undef, "--solution_directory ''", 19);
is($exit_code, 0, "count_liberties makes boards of height 19");
like($output, qr/^ width 17: /m, "Shows the last calculated width");
unlike($output, qr/^ width 18: /m, "Does not show a width that is not calculated");
is(() = $output =~ /^Solution \d+x19: \d+ liberties$/mg, 19, "A board for every width");

($exit_code, $output) = count_liberties("first", "--solution_directory ''", 4);
is($exit_code, 0, "The second search finds the group");
like($output, qr/^Solution 1x4: 2 liberties\n\*\*\*\n(?:\*[.O]\*\n){4}\*\*\*\n/m, "Board from the second search");
unlike($output, qr/separate groups|PROVEN|ERROR/, "All boards are one group");

($exit_code, $output) = count_liberties("always", "--solution_directory ''", 4);
isnt($exit_code, 0, "Error if no single group has the maximum");
like($output, qr/^No single group on 2x4 has 5 liberties, but these separate groups together do:\n\*{4}\n\*\.O\*\n\*\.\.\*\n\*O\.\*\n\*\.\.\*\n\*{4}\n/m, "Board with separate groups");
like($output, qr/^NOT PROVEN: No single group on 2x4 has 5 liberties/m, "Not proven");
