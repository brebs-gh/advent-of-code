% https://adventofcode.com/2026/day/3
% https://swi-prolog.discourse.group/t/advent-of-code-2026/9940/1

% ?- time(day3(P1, P2)).
% 0.246 seconds


day3(P1, P2) :-
	phrase_from_file(parse_hashes(1, 1), 'aoc2026_day3_input.txt'),
	find_squares_including_rotation(0, P1),
	find_squares_including_rotation(_, P2).


parse_hashes(_, _) --> [].
parse_hashes(Row, _Col) -->
	[10],
	!,
	{	Row1 is Row + 1 },
	parse_hashes(Row1, 1).
parse_hashes(Row, Col) -->
	"#",
	!,
	{	assertz(hash_row_col(Row, Col)),
		Col1 is Col + 1
	},
	parse_hashes(Row, Col1).
parse_hashes(Row, Col) -->
	".",
	!,
	{	Col1 is Col + 1 },
	parse_hashes(Row, Col1).


% Can unify Rot = 0 for part 1
find_squares_including_rotation(Rot, Part) :-
	% Taking advantage of indexed terms
	findall(square(Row, Col, Size, Rot), (
		% Find top-left of square
		hash_row_col(Row, Col),
		% Find bottom-left of square
		% Performance optimisation for part 1
		(	Rot == 0
		->	ColBL = Col
		;	true
		),
		hash_row_col(RowBL, ColBL),
		RowBL > Row,
		Col >= ColBL,
		Rot is Col - ColBL,
		Size is RowBL - Row,
		% Find bottom-right of square
		RowBR is Row + Size + Rot,
		ColBR is Col + Size - Rot,
		hash_row_col(RowBR, ColBR),
		% Find top-right of square
		RowTR is Row + Rot,
		ColTR is Col + Size,
		hash_row_col(RowTR, ColTR)
	), Squares),
	length(Squares, Part).
