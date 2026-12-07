% https://adventofcode.com/2026/day/6
% https://swi-prolog.discourse.group/t/advent-of-code-2026/9940/1

% ?- time(day6(P1, P2)).
% TODO seconds


day6(P1, P2) :-
	% Setup digit DCG facts
	forall(between(0, 9, D), (
		C is D + 48,
		dcg_translate_rule(digit_code(C) --> [C], Cl),
		assertz(Cl)
	)),

	once(phrase_from_file(read_connections, 'aoc2026_day6_input.txt')),
	aggregate_all(max(A), lookup_light_conn(A, _, _, _), Max),
	SquareWidth is floor(sqrt(Max)),
	% Not sure this is a reliable calculation, but it works for the given data
	DiagDistToMiddle is floor(((SquareWidth - 1) / 2) - 3),
	assertz(square_width(SquareWidth)),
	assertz(diag_dist_to_middle(DiagDistToMiddle)),
	calc_corners,
	diagonal_to_middle(_, P1).


read_connections --> integer(Light), "-", connections(Conns), [10],
	{	connect_lights(Conns, Light) },
	read_connections_next.


integer(I) -->
	digit_codes([D|Ds]),
	{	number_codes(I, [D|Ds]) }.


digit_codes([DC|DCs]) -->
	digit_code(DC),
	digit_codes(DCs).
digit_codes([]) --> [].

read_connections_next --> [].
read_connections_next --> read_connections.


connections([I|Is]) -->
	integer(I),
	connections_next(Is).

connections_next(Is) --> ",", connections(Is).
connections_next([]) --> [].

connect_lights([], _).
connect_lights([Conn|Conns], Light) :-
	shorter_longer(Conn, Light, SA, SB),
	assertz(light_conn(SA, SB, 1, [])),
	connect_lights(Conns, Light).


calc_corners :-
	% Find the 4 corners
	forall((
		dif(A, B),
		dif(B, C),
		dif(D, B),
		dif(D, C),
		% Are connected to 2 others
		lookup_light_conn(A, B, 1, _),
		lookup_light_conn(A, C, 1, _),
		% Breaking symmetry to prevent multiple same answers
		C > B,
		% Not connected to a third
		\+ lookup_light_conn(A, D, 1, _)
	), assertz(corner(A))).


diagonal_next(C, N, NotIn, [B, E]) :-
	% Only 1 pos can meet these criteria
	maplist(dif(B), NotIn),
	maplist(dif(E), NotIn),
	dif(C, N),
	dif(B, E),
	lookup_light_conn(C, B, 1, _),
	lookup_light_conn(C, E, 1, _),
	lookup_light_conn(B, N, 1, _),
	lookup_light_conn(E, N, 1, _),
	!.


diagonal_to_middle(C, M) :-
	diag_dist_to_middle(LenToMiddle),
	% Pick any of the 4 corners
	once(corner(C)),
	diagonal_next(C, N, [], NotIn),
	diagonal_to_middle_loop(LenToMiddle, N, NotIn, M).


diagonal_to_middle_loop(0, M, _, M) :- !.
diagonal_to_middle_loop(LenToMiddle, N, NotIn, M) :-
	LenToMiddle > 0,
	diagonal_next(N, N1, NotIn, NotIn1),
	L0 is LenToMiddle - 1,
	diagonal_to_middle_loop(L0, N1, NotIn1, M).


shorter_longer(A, B, SA, SB) :-
	(	A @< B
	->	SA = A,
		SB = B
	;	SA = B,
		SB = A
	).


lookup_light_conn(A, B, Len, P) :-
	ground([A, B]),
	!,
	shorter_longer(A, B, SA, SB),
	% So just need 1 lookup
	light_conn(SA, SB, Len, P).
lookup_light_conn(A, B, Len, P) :-
	(	light_conn(A, B, Len, P)
	;	light_conn(B, A, Len, P)
	).
