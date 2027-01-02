CXXFLAGS = -std=c++14 -O3 -march=native -fopenmp -Wall -Wextra
# Empty if ccache is not installed. "make CCACHE=" compiles without ccache
CCACHE := $(shell command -v ccache 2>/dev/null)

PROGRAMS = prove_liberties test_small_boards test_group_search check_lowest_change check_lowest_waste \
	check_lowest_waste_multiples_of_3 check_proof_small_boards

all: prove_liberties

HEADERS = big_number.hpp board_rules.hpp column_portions.hpp contact_look_ahead.hpp covered_columns.hpp \
	count_groups.hpp count_recurrence.hpp \
	general_rule.hpp go_back.hpp group_search.hpp look_ahead.hpp lowest_sum.hpp memory_blocks.hpp \
	packed_columns.hpp parallel_lists.hpp part_matcher.hpp recurrence.hpp relative_prover.hpp waste_limits.hpp

# ccache only caches compiling, so linking is a separate step
$(PROGRAMS): %: %.o
	$(CXX) $(CXXFLAGS) -o $@ $^

$(PROGRAMS:=.o) revision.o: %.o: %.cpp
	$(CCACHE) $(CXX) $(CXXFLAGS) -c -o $@ $<

prove_liberties: revision.o

prove_liberties.o: $(HEADERS)

# The revision is a hash of the sources of the program, the parent is the last commit.
# This is checked on every build, but the file only changes if the hash is different.
# Without git, or if git does not know these sources, the parent is unknown
revision.cpp: FORCE
	@revision=$$(cat Makefile prove_liberties.cpp $(HEADERS) | sha1sum | cut -d " " -f 1); \
	if ! grep -q "\"$$revision\"" $@ 2>/dev/null; then \
	    parent=$$(git ls-files --error-unmatch prove_liberties.cpp >/dev/null 2>&1 && \
	        git rev-parse HEAD 2>/dev/null) || parent=unknown; \
	    printf 'extern char const current_revision[] = "%s";\nextern char const parent_revision[] = "%s";\n' \
	        "$$revision" "$$parent" > $@.new && mv $@.new $@; \
	fi

FORCE:

test_small_boards.o: prove_liberties.cpp lowest_waste.hpp \
	lowest_waste_multiples_of_3.hpp $(HEADERS)

test_group_search.o: big_number.hpp count_recurrence.hpp recurrence.hpp count_groups.hpp general_rule.hpp group_search.hpp waste_limits.hpp go_back.hpp board_rules.hpp \
	memory_blocks.hpp parallel_lists.hpp

check_lowest_change.o: board_rules.hpp look_ahead.hpp

check_lowest_waste.o: row_by_row.hpp lowest_waste.hpp

check_lowest_waste_multiples_of_3.o: row_by_row.hpp \
	lowest_waste_multiples_of_3.hpp lowest_waste.hpp

# The proofs for all heights at once
check_proofs: check_lowest_change check_lowest_waste check_lowest_waste_multiples_of_3
	./check_lowest_change
	./check_lowest_waste
	./check_lowest_waste_multiples_of_3

# The single proof for all sizes in PROOF.md
check_single_proof: check_proof_small_boards
	./check_proof_small_boards
	python3 check_proof_combs.py

test: prove_liberties test_small_boards test_group_search check_proofs check_single_proof
	./test_small_boards
	./test_group_search
	./prove_liberties --quiet 6 9 12 15 18 21
	./prove_liberties --quiet 7 8 10 11 13 14 16 17
	./prove_liberties --quiet --equal 6 9 12 15 18 21
	./prove_liberties --quiet --equal 7 8 10 11 13 14
	./prove_liberties --quiet --equal --less_memory 8 10 17
	./prove_liberties --quiet --solution 18
	./prove_liberties --quiet --solution --width 22..24 24
	./prove_liberties --quiet --solution 7 8 10 11 13 14 16 17
	./prove_liberties --quiet --only_multiples_of_3 --solution --width 27 31
	./prove_liberties --quiet --solution --width 10-12 10 12
	# Impossible widths must be refused before anything is done
	! ./prove_liberties --quiet --solution --width 12..10 10 2>/dev/null
	! ./prove_liberties --quiet --solution --width 20..23 18 24 2>/dev/null
	./prove_liberties --count --quiet 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17
	./prove_liberties --count --quiet --cover --solution --width 15 17
	./prove_liberties --count --quiet --solution --width 1:8 5 7
	# The same numbers as in README.md: with a search, by adding counts and with a recurrence
	./prove_liberties --count --quiet --solution --width 37 7 | grep ' 344964276 groups'
	./prove_liberties --count --quiet --width 36..37 7 | grep ' 344964276 groups'
	./prove_liberties --count --quiet --width 999..1000 6 | grep ' 1016 groups'
	./prove_liberties --count --quiet --recurrence --solution 9 12
	./prove_liberties --count --quiet --recurrence --cover --solution --width 15 14

clean:
	rm -f $(PROGRAMS) $(PROGRAMS:=.o) revision.o revision.cpp

.PHONY: FORCE all check_proofs check_single_proof test clean
