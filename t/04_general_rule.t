# count_liberties must compare the general rule with the lower bound, also for
# widths that it did not calculate

use strict;
use warnings;

use Test::More tests => 15;
use FindBin qw($Bin);

# Returns the exit code and everything count_liberties prints. If
# $wrong_repeat_width is given it finds a wrong rule from that width on
sub count_liberties {
    my ($wrong_repeat_width, @arguments) = @_;
    local $ENV{PERL5LIB} = join(":", $Bin, @INC);
    local $ENV{WRONG_REPEAT_WIDTH} = $wrong_repeat_width;
    my @wrong_repeat = defined $wrong_repeat_width ? "-MWrongRepeat" : ();
    my $output = `$^X @wrong_repeat $Bin/../bin/count_liberties --norestart --quiet @arguments 2>&1`;
    return $? >> 8, $output;
}

for my $option ("", "--count_chains") {
    my ($exit_code, $output) = count_liberties(undef, $option, 1, 12);
    is($exit_code, 0, "Correct rules are accepted $option");
    is(() = $output =~ /General rule/g, 12, "All rules are printed $option");
    unlike($output, qr/PROVEN|ERROR/, "No complaints $option");
}

# The maximums for height 4 are 2, 4, 8, 9, 11, 14, 16. If the columns of width 3
# look the same as those of width 2 the rule is 4 more for each next width
my ($exit_code, $output) = count_liberties(2, "--count_chains", 4, 4);
isnt($exit_code, 0, "Rule that is too high is an error with --count_chains");
like($output, qr/^NOT PROVEN: Height 4, width 4 gives 12 liberties instead of 9 \(from the general rule\)/m, "Not proven");
like($output, qr/^To see separate groups .* run: count_liberties --count_chains --solution 4$/m, "Says how to see the groups");
unlike($output, qr/General rule for/, "Rule that is not proven is not printed");

($exit_code, $output) = count_liberties(2, 4, 4);
isnt($exit_code, 0, "Rule that is too high is an error without --count_chains");
like($output, qr/^PROGRAM ERROR: Expected at most 9, got 12 for board 4x4 \(from the general rule\)/m, "Program error");
unlike($output, qr/General rule for/, "Rule that is too high is not printed");

# If width 4 looks the same as width 3 the rule is 1 more for each next width
($exit_code, $output) = count_liberties(3, "--count_chains", 4, 4);
like($output, qr/^PROGRAM ERROR: Expected at least 11, got 10 for board 5x4 \(from the general rule\)/m, "Rule that is too low");
unlike($output, qr/General rule for/, "Rule that is too low is not printed");
