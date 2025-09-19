% 5.1 #3 Загрузите из файла программу FWGC.PL. Найдите решения.

% а) фермер перевозит волка, козла и капусту на другой берег.
% ?-go(state(east, east, east, east), state(west, west, west, west)).
% A solution is:
% The farmer takes the Goat fromwest of the river to east
% The farmer crosses the river from east to west
% The farmer takes the cabbage from west of the river to east
% The farmer takes the Goat fromeast of the river to west
% The farmer takes the Wolf from west of the river to east
% The farmer crosses the river from east to west
% The farmer takes the Goat fromwest of the river to east
% true

% b) фермер перевозит волка, козла и капусту на другой берег, а сам возвращается.
% true

% c) фермер перевозит на другой берег волка и козла, а капуста уже находится на том берегу.
% ?-go(state(east, east, east, west), state(west, west, west, west)).
% A solution is:
% The farmer takes the Goat fromwest of the river to east
% The farmer crosses the river from east to west
% The farmer takes the Wolf from west of the river to east
%  true

% d) фермер перевозит на другой берег волка и козла, а капусту оставляет.
% A solution is:
% The farmer takes the Wolf from west of the river to east
% The farmer crosses the river from east to west
% The farmer takes the Goat from west of the river to east
% true

% e) фермер перевозит на другой берег волка и капусту, а козёл  уже ждет на том берегу.
% A solution is:
% The farmer takes the Goat from west of the river to east
% The farmer crosses the river from east to west
% The farmer takes the cabbage from west of the river to east
% The farmer takes the Goat from east of the river to west
% The farmer takes the Wolf from west of the river to east
% true

connected(b, c).
connected(b, e). 
connected(c, d). 
connected(c, b).
connected(d, e).
connected(d, h).
connected(d, c).
connected(e, f). 
connected(e, j). 
connected(e, d). 
connected(e, b).
connected(f, i). 
connected(f, h). 
connected(f, e).
connected(g, j). 
connected(i, k).
connected(i, f).
connected(i, j). 
connected(k, l). 
connected(k, i).
connected(l, j).
connected(l, k).
connected(j, l).
connected(j, i).
connected(j, g).
connected(j, e).

windows(b, 1).  
windows(c, 1).  
windows(h, 3). 
windows(f, 1).
windows(i, 1).
windows(k, 2). 
windows(l, 1).
windows(_, 0). 

treasure(g). 
treasure(l).

% 5.2 # 1 Напечатать список комнат, через которые лежит путь из комнаты А к комнате G, выбранный Прологом.
path2(A, G, [A, G]) :- connected(A, G).  
path2(A, G, [A|Path]) :- connected(A, X), path2(X, G, Path).  

% 5.3 #1 Напечатать список комнат, через которые лежит путь из комнаты А к комнате G, при входе в комнату X печатать "entering room X".
path3(A, A, [A]) :- write('Entering room '), write(A), nl.  
path3(A, G, [A|Path]) :- connected(A, X), write('Entering room '), write(A), nl, path3(X, G, Path).

% 5.4 #1 Посчитать и напечатать количество комнат, через которые надо пройти  из комнаты А к G. Найденный пусть также нужно вывести в качестве ответа.
path4(A, G, Path, Count) :- path2(A, G, Path), length(Path, Count).
    
% 5.5 #1 Пройти  из комнаты А к комнате L ,не входя в комнату E.
path5(A, A, _, [A]).
path5(A, L, Avoid, [A|Path]) :-
    connected(A, X),  
    X \= Avoid,      
    path5(X, L, Avoid, Path). 

% 5.6 #1 Найти и напечатать все возможные пути из комнаты А  в комнату L.
path6(A, L, Path) :-
    findall(P, travel(A, L, [A], P), Path).
    
travel(X, X, Path, Path).
travel(X, G, Visited, Path) :-
    connected(X, Y),
    \+ member(Y, Visited),
    append(Visited, [Y], VisitedNew),
    travel(Y, G, VisitedNew, Path).
    
% 5.7 #2  В некоторых комнатах есть окна. Например, в комнате H их целых три.  Надо посчитать количество окон в комнатах, через которые лежит путь из комнаты А к комнате L.
path7(X, L, Path, Count) :-
    travel(X, L, [X], Path),
    count_windows(Path, Count),!.
count_windows([], 0).
count_windows([H|T], Count) :-
    windows(H, N),
    count_windows(T, Rest),
    Count is N + Rest.
    
% 5.8 #2  Найти самый короткий путь из комнаты А к комнате L, используя assert и retract. Идея состоит в следующем: надо задать заведомо самый длинный путь way(М), а затем, перебирая все возможные пути к L, заменять way(M) на более короткий,используя при этом assert и retract.
path8(X, L, Shortest) :-
    retractall(way(_)),        % Удаляем ранее сохраненные пути
    assert(way([])),           % Инициализируем путь как пустой список
    findall(Path, travel(X, L, [X], Path), Paths),  % Находим все пути
    update_shortest(Paths),
    way(Shortest).

update_shortest([]).           % Если путей нет, ничего не делаем
update_shortest([Path|Rest]) :-
    way(Current),
    (Current == [] ->         % Если текущий путь еще не установлен
        retract(way(Current)), assert(way(Path))
    ; 
        length(Path, L1),
        length(Current, L2),
        (L1 < L2 -> retract(way(Current)), assert(way(Path)); true)
    ),
    update_shortest(Rest).
    

% 5.9 #2  Сделать то же, что в пункте 5.8, но без assert и retract.
path9(X, L, Shortest) :-
    findall(Path, travel(X, L, [X], Path), Paths), 
    sort_by_length(Paths, [Shortest|_]).             

includes_all_treasure(Path) :-
    findall(Room, treasure(Room), TreasureRooms),
    subset(TreasureRooms, Path).

sort_by_length(Paths, Sorted) :-
    maplist(add_length, Paths, PathsWithLength),
    sort(1, @=<, PathsWithLength, SortedWithLength),
    pairs_values(SortedWithLength, Sorted).

add_length(Path, Length-Path) :-
    length(Path, Length).

% 5.10 #4 Найти кратчайший путь, проходящий  из комнаты А через все комнаты с кладом   (клад в комнате обозначается знаком $)
path10(X, Shortest) :-
    findall(Path, (travel(X, _, [X], Path), includes_all_treasure(Path)), Paths),
    sort_by_length(Paths, [Shortest|_]).