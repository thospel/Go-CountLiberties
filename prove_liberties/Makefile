CXXFLAGS = -std=c++14 -O3 -march=native -fopenmp -Wall -Wextra

all: prove_liberties

HEADERS = board_rules.hpp contact_look_ahead.hpp covered_columns.hpp count_groups.hpp general_rule.hpp go_back.hpp \
	group_search.hpp look_ahead.hpp lowest_sum.hpp packed_columns.hpp \
	part_matcher.hpp relative_prover.hpp waste_limits.hpp

prove_liberties: prove_liberties.o revision.o
	$(CXX) $(CXXFLAGS) -o $@ $^

prove_liberties.o: prove_liberties.cpp $(HEADERS)
	$(CXX) $(CXXFLAGS) -c -o $@ $<

revision.o: revision.cpp
	$(CXX) $(CXXFLAGS) -c -o $@ $<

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

test_small_boards: test_small_boards.cpp prove_liberties.cpp lowest_waste.hpp \
	lowest_waste_multiples_of_3.hpp $(HEADERS)
	$(CXX) $(CXXFLAGS) -o $@ $<

test_group_search: test_group_search.cpp count_groups.hpp general_rule.hpp group_search.hpp waste_limits.hpp go_back.hpp board_rules.hpp
	$(CXX) $(CXXFLAGS) -o $@ $<

check_lowest_change: check_lowest_change.cpp board_rules.hpp look_ahead.hpp
	$(CXX) $(CXXFLAGS) -o $@ $<

check_lowest_waste: check_lowest_waste.cpp row_by_row.hpp lowest_waste.hpp
	$(CXX) $(CXXFLAGS) -o $@ $<

check_lowest_waste_multiples_of_3: check_lowest_waste_multiples_of_3.cpp row_by_row.hpp \
	lowest_waste_multiples_of_3.hpp lowest_waste.hpp
	$(CXX) $(CXXFLAGS) -o $@ $<

# The proofs for all heights at once
check_proofs: check_lowest_change check_lowest_waste check_lowest_waste_multiples_of_3
	./check_lowest_change
	./check_lowest_waste
	./check_lowest_waste_multiples_of_3

check_proof_small_boards: check_proof_small_boards.cpp
	$(CXX) $(CXXFLAGS) -o $@ $<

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
	./prove_liberties --quiet --solution --width 22 24
	./prove_liberties --quiet --solution 7 8 10 11 13 14 16 17
	./prove_liberties --quiet --only_multiples_of_3 --solution --width 27 31
	./prove_liberties --count --quiet 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17
	./prove_liberties --count --quiet --cover --solution --width 15 17

clean:
	rm -f prove_liberties test_small_boards test_group_search check_lowest_change check_lowest_waste \
	check_lowest_waste_multiples_of_3 check_proof_small_boards prove_liberties.o revision.o revision.cpp

.PHONY: FORCE all check_proofs check_single_proof test clean
