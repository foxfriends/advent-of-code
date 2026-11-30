:- use_module(library(clpfd)).
:- use_module(library(dcg/basics)).

ingredient(ing(Cap, Dur, Fla, Tex, Cal)) -->
    string(_),
    ": capacity ", !, integer(Cap),
    ", durability ", integer(Dur),
    ", flavor ", integer(Fla),
    ", texture ", integer(Tex),
    ", calories ", integer(Cal).

ingredients([]) --> [].
ingredients([I | Is]) --> ingredient(I), "\n", ingredients(Is).

combine([0, 0, 0, 0, 0], [], []).
combine([A, B, C, D, E], [ing(IA, IB, IC, ID, IE) | Is], [Q | Qs]) :-
    combine([RA, RB, RC, RD, RE], Is, Qs),
    A #= IA * Q + RA,
    B #= IB * Q + RB,
    C #= IC * Q + RC,
    D #= ID * Q + RD,
    E #= IE * Q + RE.

solve([A, B, C, D, E], Is) :-
    length(Is, L),
    length(Qs, L),
    Qs ins 0..100,
    sum(Qs, #=, 100),
    A #> 0,
    B #> 0,
    C #> 0,
    D #> 0,
    combine([A, B, C, D, E], Is, Qs).

main :-
    read_stream_to_codes(user_input, Input),
    string_codes(Input, InputCodes),
    phrase(ingredients(Ingredients), InputCodes),
    solve([A, B, C, D, 500], Ingredients),
    once(labeling([ff, max(A * B * C * D)], [A, B, C, D])),
    Ans is A * B * C * D,
    write(Ans), write("\n").
