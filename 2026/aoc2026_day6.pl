% https://adventofcode.com/2026/day/6
% https://swi-prolog.discourse.group/t/advent-of-code-2026/9940/1

% ?- time(day6(P1, P2)).
% 0.107 seconds


day6(P1, P2) :-
	% Setup digit DCG facts
	forall(between(0, 9, D), (
		C is D + 48,
		dcg_translate_rule(digit_code(C) --> [C], Cl),
		assertz(Cl)
	)),

	once(phrase_from_file(read_connections, 'aoc2026_day6_input.txt')),
	calc_corners,
	diagonal_to_middle_converge(P1).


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
	assertz(light_conn(Conn, Light, 1, [])),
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


diagonal_next(C, NotIn, N, [B, E]) :-
	% Heading from corner to centre diagonally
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


diagonal_to_middle_converge(M) :-
	% Pick any 2 corners, and converge from corners into middle
	once(corner(C1)),
	dif(C1, C2),
	once(corner(C2)),
	diagonal_to_middle_loop(c(C1, []), c(C2, []), M).


% Converged in middle
diagonal_to_middle_loop(c(M, _), c(M, _), M) :- !.
diagonal_to_middle_loop(c(N1, NI1), c(N2, NI2), M) :-
	diagonal_next(N1, NI1, P1, NJ1),
	diagonal_next(N2, NI2, P2, NJ2),
	diagonal_to_middle_loop(c(P1, NJ1), c(P2, NJ2), M).


lookup_light_conn(A, B, Len, P) :-
	(	light_conn(A, B, Len, P)
	;	light_conn(B, A, Len, P)
	).
