# NAME

count\_liberties - Calculate the maximum number of liberties one group on a go board can have

# SYNOPSIS

    count_liberties --blib <other_options>
    count_liberties [--solution] [--quiet] [[<min_n>] <max_n>]
    count_liberties [--count_chains] <other_options>
    count_liberties --count_chains --solution [--solution_directory <directory>] <other_options>
    count_liberties [--save_thread] [-t <threads>] [--threads <threads>] <other_options>
    count_liberties [--tcmalloc] [--jemalloc] [--llmalloc] [--libcmalloc] [--hugepages [mount_point]] <other_options>
    count_liberties [--map_load_factor <float>] [--topology_load_factor <float>]  <other_options>
    count_liberties [--generalize] [--paranoid <file>] <other_options>
    count_liberties [--html <file>] <other_options>
    count_liberties [--stats] [--dump] <other_options>
    count_liberties [--sizes] [--debug_max_size] [--debug_history] <other_options>
    count_liberties [--history_bits <n>] <other_options>
    count_liberties [--profile [<file>]] <other_options>
    count_liberties [--nice [<level>]] <other_options>
    count_liberties [--version] [-h] [--help]

# DESCRIPTION

This program calculates the maximum number of liberties a single group can have on a go board of given height. It will output a table and rule which answers this question for any board width. Optionally also gives a sample solution.

If no arguments are given it runs for all board heights from 1 to the maximum supported size. With one argument it only runs for that board size. With two arguments it runs for all sizes in the range defined by these arguments.

# OPTIONS

- --blib

    Add this option to load libraries from the current compilation directory instead of from the installed libraries. You must give this option if you want to run the current development version before it is installed. This option is not processed normally and must be given before any other options.

- --solution

    After working out the maximum number of liberties for a given board height also prints sample groups that reach this number of liberties for all board widths not greater than the height.

    This is done by following back a trail of breadcrumbs from the final column to the initial one. However during the forward calculation the old states repeatedly get dropped to save memory. So instead the forward run is repeated again and again using more and more constraints from previous runs to zoom in on an actual solution. If such a run does not reach the known maximum it is done once more while keeping columns that are only equally good as others, which is slower but can not lose the maximum. Once a solution for a given width is found it is cut on each column and checked if that happens to give a valid solution for a smaller board width. If so that is also printed as an "extra" solution. The program then doesn't have to bother to work out a solution for that board width since we already got one for free. The whole process is repeated until for all widths not larger than the height an example has been generated.

    Which solution will be found is not deterministic if there is more than one thread.

    Together with [--count\_chains](#count_chains) this works in a different way, see [--solution\_directory](#solution_directory).

- --solution\_directory &lt;directory>

    Only used for the combination of [--count\_chains](#count_chains) and [--solution](#solution). In that case the program saves part of the columns while calculating the maximums. After that it goes back from the right edge of the board to the left, for all board widths at the same time, and calculates the columns that were not saved again. This takes at most about as long as calculating the maximums. Each time it has gone back through one board column it prints a line with the width that is left, how long that took, how many columns it is following (the ones that can still become a solution) and the memory.

    For most heights the complete column set repeats well before the square board. If at least one more repeat fits on the board the program calculates that, checks that the columns are the same again and saves all of them. These are then used for all larger widths, both for the maximums and while going back. The lines for these widths have no time, number of columns and signature, but say which calculated width they repeat and how many liberties are added:

        width 16: 192 (not calculated, repeats width 13 with 37 more liberties)

    The columns are saved in a file in the current directory, or in the directory given by this option. If the directory is an empty string (`--solution_directory ""`) they are kept in memory. The file is compressed if the program was compiled with zstd. Its name is removed immediately after creating it, so you will not see the file and it is always gone when the program stops, however that happens. The program tells how many bytes it needed, and how long the threads on average waited for reading and writing the file.

    Every board is checked before it is printed: it must be one group, and the liberties are counted again. If no single group is found for some width the program searches again for that width while keeping more columns. That is a lot slower and needs more memory, but it finds a group if there is one. If there is none, the program shows a board where several groups together have that number of liberties, and at the end stops with the message `NOT PROVEN`. The solutions that are found do not depend on the number of threads.

- --count\_chains

    Use a method that only remembers how many separate chains of stones the last known points contain instead of which stones are connected. This gives the same results but is a lot faster and uses a lot less memory. It works for board heights up to `31`, if you have enough memory and patience. A warning is given if the program probably needs more memory than is available.

    In principle this method could combine stones that can never become one group and give a number that is too high, but never one that is too low. So the result is proven if there is a group with that number of liberties, which is the case if it is equal to the lower bound that the program knows for each board size. If the number is higher the program stops with the message `NOT PROVEN` and the height and width where it happened. The general rule is compared with the lower bound for all widths, also those that were not calculated.

    The program also says which command to run to check if a single group really can have the higher number. That command uses [--solution](#solution), which looks for such a group. The program never starts that by itself since it takes more time and needs space to save columns.

    The memory in the output lines is the most memory the program really used up to that point (without this option it is the size of the address space).

    This option can not be combined with `--stats`, `--dump`, `--debug_max_size`, `--debug_history`, `--history_bits`, `--map_load_factor` and `--topology_load_factor`.

- --quiet

    Don't print progress information, only final results

- --threads &lt;threads>, -t &lt;threads>

    Run the program with `threads` processing threads. Defaults to the number of logical CPUs.

- --save\_thread

    If given start up one less new thread and instead also use the main thread as a computation thread.

    Defaults to true.

- --nice \[level\]

    Run program under [nice(1)](http://man.he.net/man1/nice). Level defaults to `10`.

- --tcmalloc

    Use [tcmalloc](http://goog-perftools.sourceforge.net/doc/tcmalloc.html) as memory allocator.

- --jemalloc

    Use [jemalloc](http://jemalloc.net/) as memory allocator.

- --llmalloc

    Use [llmalloc](https://locklessinc.com/install_linux.shtml) as memory allocator.

- --libcmalloc

    Use standard libc malloc as memory allocator. If this option is not given the program tries to find any of the previously mentioned mallocs and use that. Only if none of them is found does it fall back to standard libc malloc.

- --hugepages \[mount\_point\]

    Use [hugepages](https://www.kernel.org/doc/Documentation/vm/hugetlbpage.txt) from hugetlbfs `mount_point`. If `mount_point` is not given the program tries to autodetect it.

    This option implies [--tcmalloc](#tcmalloc)

- --map\_load\_factor &lt;float>

    The load at which an internal datastructure resizes

- --topology\_load\_factor &lt;float>

    The load at which an internal datastructure resizes

- --generalize

    Determine the general rule. This means the program keeps widening the board until the exact same column topology set repeats. Since each column topology set follows exactly from the previous one this means from now on the columns keep repeating with a fixed growth pattern of the liberties.

    By default the column sets are only compared using their hash signature. In principle this could give a false positive. While this is insanely unlikely (the chance your computer makes a mistake is higher), you can force a complete set compare by giving the [paranoid option](#paranoid).

    The combination of [--count\_chains](#count_chains) and [--solution](#solution) always uses such a repeat, also with `--nogeneralize`. That option then only means that the rule is not printed and that the program does not go on past the square board to look for it.

- --paranoid &lt;file>

    If this option is given (while [--generalize](#generalize) is true) the column set (each column together with how many liberties it is below the maximum) is written to the given file as soon as a hash signature repeats. The program then still keeps widening the board until the same signature is seen again. Then the file is read and compared to the column set. If they are different (which means we had a hash collision) the program dies with an error message. Otherwise it writes that the general rule has been verified.

    If the given filename ends in `.gz` the program will use module [PerlIO::gzip](https://metacpan.org/pod/PerlIO::gzip) to compress/decompress the file. This saves roughly half of the disk space for large boards.

    Only with this option is the proof that the general rule for a board height works for **every** board width absolutely complete.

- --html &lt;file>

    Also write output to the given file as HTML.

- --stats

    Development option

    Print out some information about each intermediate state while a column is moved to the right

- --dump

    Development option

    Print the possible columns with their liberties

- --sizes

    Development option

    Print out the sizes of several C++ objects. Used during development to make sure these objects are laid out as expected.

- --debug\_max\_size

    Development option

    Internally at some point a datastructure needs to be sorted which is done using a counting sort. This prints some helper information to make sure this is an efficient way of sorting.

- --debug\_history

    Development option

    Show some information about the breadcrumbs that are left which will allow recovery of a [solution](#solution).

- --history\_bits &lt;n>

    Development option

    Use some other number of bits to remember breadcrumbs than the builtin value (which will normally be `16` or `8`). The value must be between `1` and the builtin and is used to check that the history/breadcrumbs algorithm can handle other bit values.

- --profile \[&lt;file>\]

    Run the program under the [google perftools profiler](http://goog-perftools.sourceforge.net/doc/cpu_profiler.html) with `file` as filename to dump the profile to. Defaults to `count_liberties.pprof`.

- --version

    Print version information

- --help, -h

    Print this help

# BUGS

None known

# SEE ALSO

The inspiration for this code is from John Tromp's [Number of legal Go positions](https://tromp.github.io/go/legal.html)
