package WrongBoards;
# Load this in count_liberties with height 4 and --count_chains --solution to make
# the search for a single group fail:
#   WRONG_BOARDS=first   the first search gives 2 groups on the board of width 1
#   WRONG_BOARDS=always  the maximum for width 2 is 1 liberty too high, and only a
#                        board with 2 groups has that many liberties
use strict;
use warnings;

use Go::CountLiberties;

my $class = "Go::CountLiberties::CountChains";
no strict "refs";
no warnings "redefine";
my $find_boards = \&{"${class}::find_boards"};
my $nr_searches = 0;
*{"${class}::find_boards"} = sub {
    my ($counter, @widths) = @_;
    ++$nr_searches;
    my @boards = $find_boards->($counter, @widths);
    if ($ENV{WRONG_BOARDS} eq "first") {
        # Stones in row 1 and 3
        $boards[0] = [0, 0b0101] if $nr_searches == 1;
    } else {
        # The second search only looks for the board of width 2
        @boards[$nr_searches == 1 ? 1 : 0] =
            $nr_searches == 1 ? [0, 0b0100, 0b0001] : [0];
    }
    return @boards;
};
if ($ENV{WRONG_BOARDS} eq "always") {
    my $maximum = \&{"${class}::maximum"};
    *{"${class}::maximum"} = sub {
        my ($counter) = @_;
        return $maximum->($counter) + ($counter->width == 2);
    };
}

1;
