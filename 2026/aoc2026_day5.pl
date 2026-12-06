% https://adventofcode.com/2026/day/5
% https://swi-prolog.discourse.group/t/advent-of-code-2026/9940/1

% ?- time(day5(P1, P2)).
% 0.058 seconds


day5(P1, P2) :-
	% Setup digit DCG facts
	forall(between(0, 9, D), (
		C is D + 48,
		dcg_translate_rule(digit(D) --> [C], Cl),
		assertz(Cl)
	)),

	once(phrase_from_file(parse_buttons, 'aoc2026_day5_input.txt')),
	once(part1(P1)),
	once(part2(P2)).


parse_buttons --> "[", button_config(BC), "]",
	!,
	{	save_button_config(BC) },
	parse_buttons_next.


% Newline
parse_buttons_next --> [10], !.
parse_buttons_next --> " ", parse_buttons.


button_config(digit(D)) --> digit(D).
button_config(multiply(D)) --> "*", digit(D).
button_config(divide(D)) --> "/", digit(D).
button_config(replace(D, E)) --> digit(D), "->", digit(E).
button_config(oct) --> "oct".
button_config(bksp) --> "bksp".


apply_button(digit(D), Upto, Upto1) :-
	(	Upto == 0
	->	Upto1 = D
	;	Upto1 is (Upto * 10) + D
	).
apply_button(multiply(D), Upto, Upto1) :-
	Upto1 is Upto * D.
apply_button(divide(D), Upto, Upto1) :-
	Upto1 is floor(Upto / D).
apply_button(replace(D, E), Upto, Upto1) :-
	number_codes(Upto, Cs),
	% 48 is ASCII zero
	DC is D + 48,
	EC is E + 48,
	phrase(replace_code(DC, EC), Cs, CsR),
	number_codes(Upto1, CsR).
apply_button(oct, Upto, Upto1) :-
	% Convenient conversion to radix 8 (octal)
	format(string(Octal), '~8r', [Upto]),
	number_string(Upto1, Octal).
apply_button(bksp, Upto, Upto1) :-
	atom_codes(Upto, Cs),
	(	once(append(Cs0, [_], Cs)),
		Cs0 = [_|_]
	->	number_codes(Upto1, Cs0)
	;	Upto1 = 0
	).


replace_code(From, To), [To] --> [From], !,
	replace_code(From, To).
replace_code(From, To), [C] --> [C], !,
	% Nothing to do
	replace_code(From, To).
replace_code(_, _) --> [].


save_button_config(BC) :-
	assertz(button(BC)).


part1(P1) :-
	press_buttons_common(3, P1).


part2(P2) :-
	press_buttons_common(_, P2).


:- dynamic button_result/2.

press_buttons_common(MaxDepth, Part) :-
	retractall(button_result(_, _)),
	assertz(button_result(0, 0)),
	press_buttons(1, MaxDepth),
	findall(I, button_result(_, I), Is),
	% Duplicates already removed
	sum_list(Is, Part).


press_button(BC, Upto, Upto1) :-
	apply_button(BC, Upto, Upto1),
	% Limit of microwave display
	Upto1 =< 9999.


press_buttons(Depth, MaxDepth) :-
	% Depth limit for part 1
	(	nonvar(MaxDepth)
	->	MaxDepth >= Depth
	;	true
	),
	Depth0 is Depth - 1,
	% Do this depth (has to be in depth order, for part 1)
	findall(Upto1, (
		button_result(Depth0, Upto),
		button(BC),
		press_button(BC, Upto, Upto1),
		\+ button_result(_, Upto1),
		assertz(button_result(Depth, Upto1))
	), Uptos),
	% If we have fresh results then continue to next depth
	Uptos = [_|_],
	Depth1 is Depth + 1,
	press_buttons(Depth1, MaxDepth).
press_buttons(_, _).
