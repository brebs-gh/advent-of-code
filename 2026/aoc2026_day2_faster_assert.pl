% https://adventofcode.com/2026/day/2
% https://swi-prolog.discourse.group/t/advent-of-code-2026/9940/1

% ?- time(day2(P1, P2)).
% 0.005 seconds


% Asserts path(b, y, 4) etc. equivalent for UTF-8 codes
setup_paths(Cs) :-
	setup_paths_(Cs, Cs).


setup_paths_([], _).
% CDs is a countdown list - finished when empty
setup_paths_([_|CDs], [C|Cs]) :-
	% Copy colour character to end
	append(Cs, [C], Cs1),
	forall(nth1(I, Cs1, E), (
		assertz(path(C, E, I))
	)),
	setup_paths_(CDs, Cs1).


day2(P1, P2) :-
	setup_paths(`roygbv`),
	phrase_from_file(parse_waypoints(0'r, 0, P1), 'aoc2026_day2_input.txt'),
	part2(P2).


parse_waypoints(_Code, Dist, Dist) --> [10].
parse_waypoints(C, Upto, Dist) -->
	[C1],
	!,
	% Asserting, for fast indexed lookup in part 2
	{	assertz(waypoint(C1)),
		path(C, C1, D),
		U1 is Upto + D
	},
	parse_waypoints(C1, U1, Dist).


part2(P2) :-
	findall(D-path(C, C1, D), path(C, C1, D), LongPaths),
	keysort(LongPaths, SortedPaths),
	forall(member(LP, SortedPaths), (
		LP = _-path(C, C1, D),
		% Using asserta to populate in reverse order, longest paths first
		asserta(long_path(C, C1, D))
	)),
	calc_long_dist(0'r, 0, P2).


calc_long_dist(C, Upto, Dist) :-
	% Will backtrack from longest to shortest distances
	(	long_path(C, BestE, D),
		% Fast indexed lookup
		waypoint(BestE)
	->	once(retract(waypoint(BestE))),
		U1 is Upto + D,
		calc_long_dist(BestE, U1, Dist)
	% End of waypoints
	;	Upto = Dist
	).
