:- dynamic detailed_mode_disabled/0.
:- dynamic debug_moves/0.
:- ensure_loaded('files.pl').

%% TODO
% set_empty_board/2
% set_empty_board(+Size, -BoardOut)
%
% Leagă Board la o tablă de joc goală, cu latura de dimensiune Size.
%
% Vedeți Hints din enunț legat de posibilitățile de reprezentare.

% tabla e o o structura formata din Size si o lista de perechi
% fiecare pereche contine o pozitie (X, Y) si un tip de celula (empty, wall(N), light)
% unde wall(N) este un perete cu numarul N, iar light este un bec
% N poate fi un numar sau '' (fara numar)

% pentru fiecare pozitie (X, Y) din tabla, setez celula la empty
% folosesc predicatul findall pentru a genera toate pozitiile
set_empty_board(Size, board(Size, BoardOut)) :-
	Size1 is Size - 1,
	findall(((X, Y), empty),
			(between(0, Size1, X),
			 between(0, Size1, Y)),
			BoardOut).

%% TODO, opțional
% set_pos/4
% set_pos(+BoardIn, +Pos, +Cell, -BoardOut)
%
% Aceasta este un predicat ajutător, opțional, care NU este testat
% și pe care nu este obligatoriu să îl implementați.
% Predicatul leagă BoardOut la o tablă identică cu BoardIn, dar care la
% poziția Pos conține informațiile date în Cell.
%
% Vedeți Hints din enunț legat de posibilitățile de reprezentare.

% setez o pozitie (X, Y) din tabla BoardIn la valoarea Value,
% folosind predicatul select/3 ce elimina elementul de la pozitia data,
% apoi adaug in fata listei elementul cu pozitia (X, Y) si valoarea Value
set_pos(board(Size, BoardIn), (X, Y), Value, board(Size, BoardOut)) :-
	select(((X, Y), _), BoardIn, TempBoard),
	BoardOut = [((X, Y), Value) | TempBoard].


%% TODO
% set_walls/3
% set_walls(+BoardIn, +Walls, -BoardOut)
%
% Leagă BoardOut la o tablă de joc care conține toate elementele din
% BoardIn, și de aceeași dimensiune, la care se adaugă toți pereții
% din Walls.
% Walls este o listă de perechi Poziție - Număr (e.g. (Pos, Number)),
% unde Number poate fi un număr sau valoarea ''.
% Pentru a ști dacă o valoare este număr, folosiți predicatul number/1.
% Puteți presupune că BoardIn este o tablă goală sau conține doar
% pereți, pe alte poziții decât cele specificate în Walls.

set_walls(BoardIn, [], BoardIn).

% pentru fiecare perete din Walls, setez pozitia lui in tabla BoardIn cu set_pos,
% la un zid cu cu numarul N
set_walls(BoardIn, [((X, Y), N) | Rest], BoardOut) :-
	set_pos(BoardIn, (X, Y), wall(N), TempBoard),
	set_walls(TempBoard, Rest, BoardOut).


%% TODO
% get_board_size(+Board, -Size)
% Leagă Size la dimensiunea laturii tablei Board.
get_board_size(board(NewSize, _), NewSize).


%% TODO, opțional
% get_pos/3
% get_pos(+Board, +Pos, -Cell)
%
% Aceasta este un predicat ajutător, opțional, care NU este testat
% și pe care nu este obligatoriu să îl implementați.
% Predicatul leagă Cell la informația legată de poziția Pos, în
% tabla BoardIn.
%
% Vedeți Hints din enunț legat de posibilitățile de reprezentare.

% caut in BoardIn un tuplu de forma (pozitie, _) si leg Cell la valoarea
% corespunzatoare din pereche
get_pos(board(_, BoardIn), (X, Y), Cell) :-
	member(((X, Y), Cell), BoardIn).

%% TODO
% is_wall/2
% is_wall(+Board, +Pos)
%
% Întoarce adevărat dacă la poziția Pos din tabla Board este un perete
% (indiferent dacă este cu număr sau fără). Întoarce fals dacă la
% poziția pos nu este un perete.

% predicatul e adevarat daca pe pozitia Pos din tabla BoardIn avem un perete,
% indiferent de numarul de pe perete
is_wall(BoardIn, Pos) :- 
	get_pos(BoardIn, Pos, Cell),
	Cell = wall(_).


%% TODO
% is_free/2
% is_free(+Board, +Pos)
%
% Întoarce adevărat dacă poziția Pos din tabla Board este liberă (nu
% este perete și nu este deja o lumină acolo). Întoarce fals dacă
% poziția nu este în interiorul tablei, dacă este un perete sau dacă
% este o lumină (un bec).

% predicatul e adevarat daca pe pozitia Pos din tabla BoardIn avem o celula libera (empty)
is_free(BoardIn, Pos) :-
	get_pos(BoardIn, Pos, Cell),
	Cell = empty.

%% TODO
% is_light/2
% is_light(+Board, +Pos)
%
% Întoarce adevărat dacă la poziția Pos din tabla Board este un bec (o
% lumină)

% predicatul e adevarat daca pe pozitia Pos din tabla BoardIn avem un bec (light)
is_light(BoardIn, Pos) :-
	get_pos(BoardIn, Pos, Cell),
	Cell = light.


%% TODO
% get_number/3
% get_number(+Board, +Pos, -Number)
% Leagă Number la numărul de pe peretele de la poziția Pos pe tabla
% Board.
% Întoarce false dacă la poziția Pos nu este un perete.
% Întoarce false dacă la poziția Pos este un perete fără număr.

% predicatul e adevarat daca pe pozitia Pos din tabla BoardIn avem un perete
% (wall) cu un numar (Number)
get_number(BoardIn, Pos, Number) :- 
	get_pos(BoardIn, Pos, Cell),
	Cell = wall(Number),
	number(Number).

%% TODO
% add_light/3
% add_light(+BoardIn, +Pos, -BoardOut)
%
% Leagă BoardOut la o tablă identică cu BoardIn, doar că la poziția Pos
% se adaugă un bec (o lumină).
% Nu sunt necesare verificări aici dacă Pos este liberă sau dacă este o
% poziție legală pentru un bec.

% folosesc predicatul set_pos pentru a adauga un bec (light) pe pozitia Pos
add_light(BoardIn, Pos, BoardOut) :- 
	set_pos(BoardIn, Pos, light, BoardOut).

%% TODO
% is_pos/2
% is_pos(+Board, ?Pos)
%
% Dacă Pos este o variabilă legată la o pereche de coordonate, atunci
% predicatul întoarce adevărat dacă poziția este o poziție din
% interiorul hărții (X și Y sunt între 0 și Size - 1, inclusiv).
% Dacă Pos este o variabilă nelegată, atunci predicatul leagă Pos la o
% poziție validă de pe tablă. Soluții succesive vor lega Pos la toate
% pozițiile de pe tablă (Size * Size poziții).
%
% Hint: predicatul between/3 predefinit în prolog.

% predicatul e adevarat daca pozitia Pos este o pozitie valida pe tabla BoardIn,
% adica X si Y sunt intre 0 si Size - 1, inclusiv
is_pos(BoardIn, (X, Y)) :-
	get_board_size(BoardIn, Size),
	Size1 is Size - 1,
	between(0, Size1, X),
	between(0, Size1, Y).


%% TODO
% is_lit/2
% is_lit(+Board, +Pos)
%
% Întoarce adevărat dacă poziția Pos de pe tabla Board este luminată.
% O poziție Pos este luminată dacă se află pe acceași linie sau coloană
% cu un bec de pe hartă, și între Pos și bec nu se află niciun perete.
% Mai precis, nu există nicio poziție WP pe hartă, pe aceeași linie /
% coloană cu Pos și cu becul (două cazuri, aceeași linie și aceeași
% coloană), astfel încât poziția WP să fie între Pos și poziția becului,
% iar la poziția WP să fie un perete.
%
% Hint: predicatul sorted/4, din util.pl, și operatorul de
% negare din Prolog, \+

% verific daca pozitia nu e un perete, deoarece peretele nu poate fi iluminat
% si daca pozitia e iluminata de alt bec
is_lit(Board, Pos) :-
	\+ is_wall(Board, Pos),
	pos_has_light(Board, Pos).

% gasesc o pozitie (LightX, LightY) care contine un bec,
% apoi verific daca becul e pe aceeasi linie sau coloana ca pozitia curenta,
% apoi verific daca nu exista pereti intre pozitia curenta si pozitia becului
pos_has_light(Board, (X, Y)) :-
	is_light(Board, (LightX, LightY)),
	(LightX = X ; LightY = Y),
	\+ wall_between_pos(Board, (X, Y), (LightX, LightY)).

% verific daca exista un perete intre doua pozitii date ca parametru
wall_between_pos(Board, (X1, Y1), (X2, Y2)) :-
	% daca cele doua pozitii sunt pe aceeasi coloana
	% obtin minimul si maximul dintre cele doua pozitii,
	% apoi verific daca fiecare pozitie de pe coloana respectiva
	% contine un perete
	(X1 \= X2, Y1 = Y2,
	sorted(X1, X2, MinX, MaxX),
	between(MinX, MaxX, WallX),
	is_wall(Board, (WallX, Y1)));
	% daca cele doua pozitii sunt pe aceeasi linie
	% obtin minimul si maximul dintre cele doua pozitii,
	% apoi verific daca fiecare pozitie de pe linia respectiva
	% contine un perete
	(Y1 \= Y2, X1 = X2,
	sorted(Y1, Y2, MinY, MaxY),
	between(MinY, MaxY, WallY),
	is_wall(Board, (X1, WallY))).



%% TODO
% get_lights_around_wall/3
% get_lights_around_wall(+Board, +Pos, -N)
%
% Leagă N la numărul de lumini din jurul peretelui de la poziția Pos
% (doar pe direcții ortogonale (nord, sud, est, vest).
%
% Hint: predicatele din prolog member/2, findall/3 și predicatele din
% utils.pl directions/1, neighbor/3
get_lights_around_wall(Board, Pos, N) :- 
	% iau toate directiile posibile
	directions(Directions),

	% strang in Lights toate pozitiile vecine cu peretele, din toate directiile,
	% in care se afla o lumina
	findall(NeighborPos, (member(Direction, Directions), 
						 neighbor(Pos, Direction, NeighborPos),
						 is_light(Board, NeighborPos)), Lights),
	% in N leg numarul de lumini din lista Lights
	length(Lights, N).

%% TODO
% can_add_light/2
% can_add_light(+Board, +Pos)
%
% Întoarce adevărat dacă
% - poziția nu este un perete
% - poziția nu este deja luminată
% - pentru toți pereții aflați pe poziții vecine (ortogonal), numărul de
% pe perete, dacă există, este mai mare decât numărul de lumini deja
% aflate în jurul peretelui.
%
% Hint: forall/2, directions/1, neighbor/3

% predicatul e adevarat daca pe pozitia Pos se poate adauga o lumina, adica
% nu este un perete, e o pozitie valida, nu e luminata
can_add_light(Board, Pos) :-
	\+ is_wall(Board, Pos),
	is_pos(Board, Pos),
	\+ is_lit(Board, Pos),

	% iau toate directiile posibile
	directions(Directions),

	% iau toti peretii vecini cu Pos, din toate directiile, si numerele lor
	% si verific pentru fiecare daca numarul de pe perete este mai mare decat
	% numarul de lumini din jurul peretelui
	forall((member(Direction, Directions),
			neighbor(Pos, Direction, NeighborPos),
			get_number(Board, NeighborPos, WallNumber)),
		(get_lights_around_wall(Board, NeighborPos, LightsNumber), WallNumber > LightsNumber)).


%% TODO
% is_valid_solution/1
% is_valid_solution(Board)
%
% Întoarce adevărat dacă Board este o soluție validă a problemei.
% Trebuie verificate 3 elemente:
%
% 1) Toate pozițiile de pe tablă, care nu sunt pereți, sunt luminate.
% 2) Pentru toți pereții cu numere, pe pozițiile lor vecine ortogonal se
% află exact numărul necesar de lumini (nici mai mult, nici mai puțin).
% 3) Toate becurile sunt pe poziții care, dacă nu ar fi fost acel bec
% acolo, nu ar fi fost luminate.
is_valid_solution(Board) :- 
	% verificam daca toate pozitiile de pe tabla, care nu sunt pereti, sunt luminate
	forall((is_pos(Board, Pos), \+ is_wall(Board, Pos)), is_lit(Board, Pos)),
	
	% verificam daca pentru toti peretii cu numere, numarul de lumini din jurul lor
	% este egal cu numarul de pe perete
	forall((is_pos(Board, Pos), is_wall(Board, Pos), get_number(Board, Pos, Number)),
		(get_lights_around_wall(Board, Pos, Lights), Number =:= Lights)),
	
	% verificam daca toate becurile sunt pe pozitii care, daca nu ar fi fost acel bec
	% acolo, nu ar fi fost luminate
	forall((is_pos(Board, Pos), is_light(Board, Pos)),
		\+ would_be_lit(Board, Pos)).

would_be_lit(Board, Pos) :-
	% elimin becul de pe pozitia Pos
	set_pos(Board, Pos, empty, AuxBoard),
	
	% verific daca pozitia Pos ar fi luminata fara acel bec
	is_lit(AuxBoard, Pos).

%% TODO
% solve/2
% solve(+Board, -Solution)
%
% Leagă Solution la o tablă cu aceeași pereți ca și Board, și cu lumini
% adăugate în așa fel încât Solution să fie o soluție a jocului
% (is_valid_solution să fie adevărat pentru Solution).
%
% Hint:
% - dacă Board este o tablă validă, atunci aceasta este soluția.
% - dacă găsesc o poziție (is_pos) în Board unde pot plasa o lumină, o
% plasez acolo și dau rezultatul unui nou apel de solve.
%
% Folosiți capacitatea generativă a lui is_pos, care să întoarcă
% posibile soluții de pe hartă la încercări succesive.
solve(Board, Board) :- is_valid_solution(Board), !.
solve(Board, Solution) :-
	% daca gasesc o pozitie valida unde pot adauga o lumina, o adaug
	% si continui cu o noua incercare de a rezolva tabla
	is_pos(Board, Pos),
	can_add_light(Board, Pos),
	add_light(Board, Pos, NewBoard),

	% folosesc cut deoarece, dupa gasesc o solutie valida, nu mai vreau sa caut
	% alte solutii, ci vreau sa ma opresc la prima gasita
	solve(NewBoard, Solution), !.
