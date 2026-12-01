% https://adventofcode.com/2026/day/1
% https://swi-prolog.discourse.group/t/advent-of-code-2026/9940/1

% ?- time(day1(P1, P2)).
% 0.019 seconds


day1(P1, P2) :-
	phrase_from_file(parse_lines(read_integers), 'aoc2026_day1_input.txt'),
	top3(P1, P2).


parse_lines(_PerLineGoal) --> [].
parse_lines(PerLineGoal) -->
	parse_line(Line),
	!,
	{	call(PerLineGoal, Line) },
	parse_lines(PerLineGoal).


parse_line([]) --> [10], !.
parse_line([C|Cs]) --> [C], parse_line(Cs).


read_integers(Line) :-
	number_codes(Int, Line),
	% Might as well use assert, to benefit from indexing
	assertz(integer_individual(Int)).


top3(P1, P2) :-
	forall(integer_individual(Int), group_integer(Int)),
	findall(GI, grouped_integer(GI), GIs),
	keysort(GIs, SGIs),
	reverse(SGIs, [_-I1, _-I2, _-I3|_]),
	P1 is I1 * I2 * I3,
	SGIs = [_-L1, _-L2, _-L3|_],
	P2 is L1 * L2 * L3.


:- dynamic grouped_integer/1.

group_integer(Int) :-
	(	grouped_integer(C-Int)
	->	C1 is C + 1,
		% Increment existing count for this integer
		retract(grouped_integer(C-Int)),
		assertz(grouped_integer(C1-Int))
	;	assertz(grouped_integer(1-Int))
	).
