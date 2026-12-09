% https://adventofcode.com/2026/day/7
% https://swi-prolog.discourse.group/t/advent-of-code-2026/9940/1

% Used free Google Gemini to create most of this code

% time(day7).
% 0.047 seconds

:- use_module(library(clpq)).

day7 :-
    empty_assoc(Vars0),
    once(phrase_from_file(rules(Vars0, Vars), 'aoc2026_day7_input.txt')),
    get_assoc('X', Vars, XX-XY),
    get_assoc('SHOVEL', Vars, SX-SY),
	format('~w,~w~n', [SX, SY]),
	format('~w,~w~n', [XX, XY]).

ident(Atom) --> non_space_chars(Cs),
    {   Cs \= [], atom_codes(Atom, Cs) }.

non_space_chars([C|Cs]) --> [C],
    {   C \= 0' , C \= 0'\n, C \= 0'\r },
    !,
    non_space_chars(Cs).
non_space_chars([]) --> [].

signed_int(N) --> "+", !, unsigned_int(N).
signed_int(N) --> "-", !, unsigned_int(U), { N is -U }.
signed_int(N) --> unsigned_int(N).

integer(N) --> signed_int(N).

unsigned_int(N) -->
    digits(Ds),
    {   Ds \= [], number_codes(N, Ds) }.

digits([D|Ds]) --> [D], { D >= 0'0, D =< 0'9 }, !, digits(Ds).
digits([]) --> [].
rules(V0, V) -->
    rule(V0, V1),
    "\n",
    !,
    rules(V1, V).
rules(V, V) --> [].

% Map each location name to a pair of CLP(Q) variables X-Y
lookup_point(Name, Pt, V0, V) :-
    (   get_assoc(Name, V0, Pt)
    ->  V = V0
    ;   put_assoc(Name, V0, Pt, V)
    ).

% 1. "A is at px,py"
rule(V0, V) -->
    ident(A), " is at ", integer(Px), ",", integer(Py),
    {   lookup_point(A, X-Y, V0, V),
        { X = Px, Y = Py }
    }.

% 2. "A is dx,dy from B"
rule(V0, V) -->
    ident(A), " is ", signed_int(Dx), ",", signed_int(Dy), " from ", ident(B),
    {   lookup_point(A, Ax-Ay, V0, V1),
        lookup_point(B, Bx-By, V1, V),
        {   Dx = Ax - Bx, Dy = Ay - By }
    }.

% 3. "A is between B and C"
rule(V0, V) -->
    ident(A), " is between ", ident(B), " and ", ident(C),
    {   lookup_point(A, Ax-Ay, V0, V1),
        lookup_point(B, Bx-By, V1, V2),
        lookup_point(C, Cx-Cy, V2, V),
	    % A is in the *middle* of B and C - can use this convenient formula
	    % rather than be concerned with whether B is larger than C
        {   Ax * 2 = Bx + Cx,
            Ay * 2 = By + Cy
		}
    }.
