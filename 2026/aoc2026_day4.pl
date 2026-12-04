% https://adventofcode.com/2026/day/4
% https://swi-prolog.discourse.group/t/advent-of-code-2026/9940/1

% ?- time(day4(P1, P2)).
% 0.024 seconds


day4(P1, P2) :-
	once(phrase_from_file(parse_barcodes(p1, 0, P1), 'aoc2026_day4_input.txt')),
	once(phrase_from_file(parse_barcodes(p2, 0, P2), 'aoc2026_day4_input.txt')).


parse_barcodes(_, N, N) --> [].
parse_barcodes(Part, U, N) -->
	parse_barcode(Part, Cs),
	{   barcode_instruction_count(Cs, Count),
		U1 is U + Count
	},
	parse_barcodes(Part, U1, N).


parse_barcode(p1, []) --> [10].
% The final newline in file
parse_barcode(p2, [], [10], []).
parse_barcode(p2, Cs) -->
	[10],
	!,
	parse_barcode(p2, Cs).
parse_barcode(Part, [C|Cs]) -->
	[E],
	% 63 is ASCII code for question mark
	{	(	E == 63
		% Keep C as var i.e. undefined
		->	true
		;	C = E
		)
	},
	parse_barcode(Part, Cs).


barcode_instruction_count(BarCode, InstrCount) :-
	% First solution is best, i.e. lowest count
	once(fit_repeating_seqs(BarCode, _, 0, InstrCount)).


fit_repeating_seqs([], [], C, C).
fit_repeating_seqs(L, [Seq|Seqs], Upto, CountReq) :-
	fit_repeating_seq(L, Seq, Rem),
	length(Seq, SeqLen),
	Upto1 is Upto + SeqLen,
	fit_repeating_seqs_next(Rem, Seqs, Upto1, CountReq).

% Can only cut off mid-sequence if at end of barcode
fit_repeating_seqs_next([], [], C, C).
fit_repeating_seqs_next([H|T], Seqs, Upto, C) :-
	fit_repeating_seqs([H|T], Seqs, Upto, C).


fit_repeating_seq([], [_|_], []).
fit_repeating_seq([H|T], [S|Ss], Rem) :-
	% Take sequence away from list
	% Is shortest sequence first
	append([S|Ss], T0, [H|T]),
	fit_repeating_seq(T0, [S|Ss], Rem).
fit_repeating_seq([H|T], [S|Ss], []) :-
	% Does the remainder fit in the sequence
	append([H|T], [_|_], [S|Ss]).
