package WrongRepeat;
# Load this in count_liberties to make it find a general rule that is wrong:
# from the width in environment variable WRONG_REPEAT_WIDTH on all sets of
# columns look the same, so one board column later the program sees a repeat.
# This only works for a single board height
use strict;
use warnings;

use Go::CountLiberties;

for my $class (qw(Go::CountLiberties Go::CountLiberties::CountChains)) {
    no strict "refs";
    no warnings "redefine";
    my $signature = \&{"${class}::signature"};
    # count_liberties asks for the signature once for each width
    my $width = 0;
    *{"${class}::signature"} = sub {
        return ++$width >= $ENV{WRONG_REPEAT_WIDTH} ? 1 : $signature->(@_);
    };
    # A repeat also needs the same number of columns
    *{"${class}::nr_entries"} = sub { return 1 };
}

1;
