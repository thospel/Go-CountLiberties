CXXFLAGS = -std=c++14 -O3 -march=native -fopenmp -Wall -Wextra

all: prove_liberties

prove_liberties: prove_liberties.cpp
	$(CXX) $(CXXFLAGS) -o $@ $<

test_small_boards: test_small_boards.cpp prove_liberties.cpp
	$(CXX) $(CXXFLAGS) -o $@ $<

test: prove_liberties test_small_boards
	./test_small_boards
	./prove_liberties --quiet 6 9 12 15 18 21
	./prove_liberties --quiet --equal 6 9 12 15 18 21
	./prove_liberties --quiet --solution 18
	./prove_liberties --quiet --solution --width 22 24

clean:
	rm -f prove_liberties test_small_boards

.PHONY: all test clean
