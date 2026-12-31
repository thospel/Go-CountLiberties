CXXFLAGS = -std=c++14 -O3 -march=native -fopenmp -Wall -Wextra

all: prove_liberties

HEADERS = board_rules.hpp contact_look_ahead.hpp covered_columns.hpp go_back.hpp \
	look_ahead.hpp lowest_sum.hpp packed_columns.hpp part_matcher.hpp relative_prover.hpp

prove_liberties: prove_liberties.cpp $(HEADERS)
	$(CXX) $(CXXFLAGS) -o $@ $<

test_small_boards: test_small_boards.cpp prove_liberties.cpp lowest_waste.hpp \
	lowest_waste_multiples_of_3.hpp $(HEADERS)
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
	python3 check_proof.py
	./check_proof_small_boards
	python3 check_proof_combs.py

test: prove_liberties test_small_boards check_proofs check_single_proof
	./test_small_boards
	./prove_liberties --quiet 6 9 12 15 18 21
	./prove_liberties --quiet 7 8 10 11 13 14 16 17
	./prove_liberties --quiet --equal 6 9 12 15 18 21
	./prove_liberties --quiet --equal 7 8 10 11 13 14
	./prove_liberties --quiet --equal --less_memory 8 10 17
	./prove_liberties --quiet --solution 18
	./prove_liberties --quiet --solution --width 22 24
	./prove_liberties --quiet --solution 7 8 10 11 13 14 16 17
	./prove_liberties --quiet --only_multiples_of_3 --solution --width 27 31

clean:
	rm -f prove_liberties test_small_boards check_lowest_change check_lowest_waste \
	check_lowest_waste_multiples_of_3 check_proof_small_boards

.PHONY: all check_proofs check_single_proof test clean
