% Укажите, красным или зеленым является отсечение в процедуре:
    %   member(X,[X|_]):-!.
    %   member(X,[_|L]) :- member(X,L).
    
% Отсечение - красное, т.к. при его изъятии меняется декларативный смысл программы
% Например:
% ?- member(X, [a, b, c]).
% С отсечением: X = a
% Без отсечения: X = a; X = b; X = c.

% 4.2.  #1Написать отношение fib(N,F), которое находит по аргументу N  (номер числа в последовательности) число Фибоначчи F.
fib(1, 1).
fib(2, 1).
fib(N, F) :-
    N > 2,                 
    N1 is N - 1,          
    N2 is N - 2,           
    fib(N1, F1),           
    fib(N2, F2),           
    F is F1 + F2.          
fib(N, F) :- (N > 0 ->  fib(N, F); write('error'), nl, true).
    
% 4.3.1 #3 Отсортируйте массив методом Шелла.Сортировка Шелла алгоритм сортировки, являющийся усовершенствованным  вариантом сортировки вставками.
% Идея метода Шелла состоит в сравнении  элементов, стоящих не только рядом, но и на определённом расстоянии  друг от друга.


shellSort(List, Rez) :-
X =.. [arr | List], 
functor(X, arr, N), 
N1 is N // 2, 
shellSort(X, N, N1, Sorted),
arr_to_list(Sorted, Rez),!.

shellSort(Rez, _, 0, Rez).
shellSort(X, N, Space, Rez) :-
Space > 0,
NextSpace is Space // 2,
shellSort(X, N, NextSpace, OldRez),
splitEveryT(OldRez, Space, N, 0, SplitX), 
insertionSort2(SplitX, RezSplit), 
splitEveryT(Rez, Space, N, 0, RezSplit).

splitEveryT(X, T, N, I, [[Val | T1] | T2]) :-
I < N, 
I1 is I + 1,
functor(X, arr, N),
arg(I1, X, Val), 
NextI is I + T,
splitEveryT(X, T, N, NextI, [T1 | T2]).

splitEveryT(X, T, N, I, [[] | Rez]) :-
I >= N,
NextI is (I + 1) mod T,
NextI \= 0,
splitEveryT(X, T, N, NextI, Rez).
splitEveryT(_, T, N, I, [[]]) :- I >= N, 0 is (I + 1) mod T.

insertionSort2([], []).
insertionSort2([H | T], [RezH | Rez]) :-
is_list(H),
insertionSort(H, RezH),
insertionSort2(T, Rez).

insertionSort([], []).
insertionSort([H | T], Rez) :-
insertionSort(T, R1),
insert(R1, H, Rez).

insert([], Val, [Val]).
insert([H | T], Val, [H | Rez]) :- Val > H,
insert(T, Val, Rez).
insert([H | T], Val, [Val, H | T]) :- Val =< H.

arr_to_list(Arr, List) :- functor(Arr, arr, N), arr_to_list(Arr, 1, N, List).
arr_to_list(_, I, N, []) :-
I > N.
arr_to_list(Arr, I, N, [H | T]) :-
I =< N,
arg(I, Arr, H),
I1 is I + 1,
arr_to_list(Arr, I1, N, T).

% 4.3.2  #1 Дополните программу предикатами ввода-вывода   
sort_3 :-
    write('list? '),
    read(List),
    shellSort(List, Sorted),
    format('answer: ~p.', [Sorted]),!.

% 4.4.1 #0.5 Метод наивной сортировки (назвать правило sort_4_1).
sort_4_1 :-
    write('list? '),
    read(List),
    sortn(List, Sorted),
    write('answer: '), write(Sorted), nl.

sortn(L1, L2) :- permutation(L1, L2), sorted(L2),!.
permutation(L, [H|T]) :- append(V, [H|U], L), append(V, U, W), permutation(W, T).
permutation([], []).
sorted([_]).
sorted([X,Y|T]) :- order(X,Y), sorted([Y|T]).
order(X, Y) :- X =< Y.
append([], L, L).
append([X|L1], L2, [X|L3]):- append(L1, L2, L3).

% 4.4.2  #0.5 Метод пузырька (назвать правило sort_4_2).
sort_4_2 :-
    write('list? '),
    read(List),
    busort(List, Sorted),
    write('answer: '), write(Sorted), nl.

busort(L, S) :- swap(L, M), !, busort(M, S).
busort(L, L) :- !.
swap([X, Y|R], [Y, X|R]) :- order(Y, X).
swap([X|R], [X|R1]) :- swap(R, R1). 


% 4.4.3  #0.5 Mетод вставки (назвать правило sort_4_3).
sort_4_3 :-
    write('list? '),
    read(List),
    insort(List, Sorted),
    write('answer: '), write(Sorted), nl.
insort([], []).
insort([X|L], M) :- insort(L, N), insortx(X, N, M).
insortx(X, [A|L], [A|M]) :- order(A, X), !, insortx(X, L, M).
insortx(X, L, [X|L]).

% 4.4.4  #0.5 Быстрая сортировка quick (назвать правило sort_4_4).
sort_4_4 :-
    write('list? '),
    read(List),
    qsort(List, Sorted),
    write('answer: '), write(Sorted), nl.
    
qsort([], []).
qsort([H|Tail], S) :- split(H, Tail, Small, Big), qsort(Small,Small1), qsort(Big, Big1), append(Small1, [H|Big1], S).
split(H, [A|Tail], [A|Small], Big) :- order(A, H), !, split(H,Tail, Small, Big).
split(H, [A|Tail], Small, [A|Big]) :- split(H, Tail, Small, Big).
split(_, [], [], []).

% 4.5. #3 Построить бесповторный упорядоченный список L3, состоящий из всех элементов, содержащихся как в списке L1, так и в списке L2.
common(L1, L2, L3) :-
    append(L1, L2, L),
    sort(L, L3).

% 4.7. #3 Определить самый распространенный элемент X в списке L. Если в списке несколько самых распространенных элементов, то ответ надо сделать в виде списка из самых распространенных элементов.
% Основной предикат для нахождения самого частого элемента

most_oft(List, X) :-
    count_elements(List, Counted),
    max_count(Counted, MaxCount),
    find_max_elements(Counted, MaxCount, X).

count_elements([], []).
count_elements([H|T], [H-Count|Counted]) :-
    count_occurrences(H, [H|T], Count),
    remove_all(H, T, Rest),
    count_elements(Rest, Counted).

count_occurrences(_, [], 0).
count_occurrences(X, [X|T], Count) :- count_occurrences(X, T, RestCount), Count is RestCount + 1.
count_occurrences(X, [Y|T], Count) :- X \= Y, count_occurrences(X, T, Count).

remove_all(_, [], []).
remove_all(X, [X|T], Rest) :- remove_all(X, T, Rest).
remove_all(X, [Y|T], [Y|Rest]) :- X \= Y, remove_all(X, T, Rest).

max_count([], 0).
max_count([_-Count|T], MaxCount) :- max_count(T, MaxCountRest), MaxCount is max(MaxCountRest, Count).

find_max_elements([], _, []).
find_max_elements([E-Count|T], MaxCount, [E|Rest]) :- Count =:= MaxCount, find_max_elements(T, MaxCount, Rest).
find_max_elements([_|T], MaxCount, Rest) :- find_max_elements(T, MaxCount, Rest).

