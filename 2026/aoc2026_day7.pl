% https://adventofcode.com/2026/day/7
% https://swi-prolog.discourse.group/t/advent-of-code-2026/9940/1

% ?- time(day7(P1, P2)).
% Currently day 1 only
% 0.189 seconds

:- use_module(library(clpfd)).


day7(P1, P2) :-
	% Setup digit DCG facts
	forall(between(0, 9, D), (
		C is D + 48,
		dcg_translate_rule(digit_code(C) --> [C], Cl),
		assertz(Cl)
	)),

	once(phrase_from_file(read_locs(Rules), 'aoc2026_day7_input.txt')),
	calc_places(Rules, Places),
	msort(Places, [P|Ps]),
	merge_place_names(Ps, P, Ms),
	memberchk(pl(shovel, ShX, ShY), Ms),
	memberchk(pl(x, BigXX, BigXY), Ms),
	places_ints(Ms, Ints),
	label([ShX, ShY]),
	% X for part 2 involves non-integer co-ordinates!
	coord_to_atom(ShX, ShY, P1).


coord_to_atom(X, Y, A) :-
	atom_codes(X, CX),
	atom_codes(Y, CY),
	append([CX, [0',], CY], Cs),
	atom_codes(A, Cs).


read_locs([Rule|Rules]) --> read_loc(Rule), [10], read_locs_next(Rules).

read_locs_next(Rules) --> read_locs(Rules).
read_locs_next([]) --> [].


read_loc(place_pos(Pl, Pos)) --> place(Pl), " is at ", pos(Pos).
read_loc(from(P1, Cs, P2)) -->
	place(P1), " is ", coords(Cs), " from ", place(P2).
read_loc(between(P1, and(P2, P3))) -->
	place(P1), " is between ", place(P2), " and ", place(P3).

coords(c(X, Y)) --> coord(X), ",", coord(Y).

coord(I) --> "+", int(I).
coord(I) --> "-", int(PI), { I is -PI }.

int(I) --> digit_codes([D|Ds]),
	{	number_codes(I, [D|Ds]) }.

pos(p(X, Y)) --> int(X), ",", int(Y).


digit_codes([D|Ds]) --> digit_code(D), !, digit_codes(Ds).
digit_codes([]) --> [].


place(pl(P, _X, _Y)) --> capital_letters([C|Cs]),
	{ 	atom_codes(P, [C|Cs]) }.


capital_letters([CL|Cs]) --> [C],
	% Converting to lower-case
	{	between(0'A, 0'Z, C), CL is C + 32 },
	capital_letters(Cs).
capital_letters([]) --> [].


calc_places([], []).
calc_places([place_pos(pl(P, X, Y), p(X, Y))|Rs], [pl(P, X, Y)|T]) :-
	calc_places(Rs, T).
calc_places([from(pl(P1, X1, Y1), c(CX, CY), pl(P2, X2, Y2))|Rs], [pl(P1, X1, Y1), pl(P2, X2, Y2)|T]) :-
	X1 #= X2 + CX, Y1 #= Y2 + CY,
	calc_places(Rs, T).
calc_places([between(pl(P1, X1, Y1), and(pl(P2, X2, Y2), pl(P3, X3, Y3)))|Rs], [pl(P1, X1, Y1), pl(P2, X2, Y2), pl(P3, X3, Y3)|T]) :-
	between_coords(X1, X2, X3),
	between_coords(Y1, Y2, Y3),
	calc_places(Rs, T).


between_coords(A, B, C) :-
	B #>= C #/\ A #= C + ((B - C) div 2) #\/ C #>= B #/\ A #= B + ((C - B) div 2).


merge_place_names([], P, [P]).
merge_place_names([pl(N, X, Y)|Ps], pl(M, A, B), Ms) :-
	(	N = M
	->	X = A,
		Y = B,
		merge_place_names(Ps, pl(M, A, B), Ms)
	;	Ms = [pl(M, A, B)|Ms0],
		merge_place_names(Ps, pl(N, X, Y), Ms0)
	).


places_ints([], []).
places_ints([pl(_, X, Y)|Ps], [X, Y|Is]) :-
	places_ints(Ps, Is).
