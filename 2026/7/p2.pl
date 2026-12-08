:- use_module(library(clpfd)).
:- use_module(library(dcg/basics)).

instruction(absolute(N, X, Y)) -->
    string_without(" ", Name), " is at ", !, integer(X), ",", integer(Y),
    { string_codes(N, Name) }.
instruction(between(N, A, B)) -->
    string_without(" ", Name), " is between ", !, string_without(" ", Aname), " and ", !, string_without("\n", Bname),
    { string_codes(A, Aname), string_codes(B, Bname), string_codes(N, Name) }.
instruction(relative(N, DX, DY, F)) -->
    string_without(" ", Name), " is ", !, integer(DX), ",", integer(DY), " from ", !, string_without("\n", From),
    { string_codes(N, Name), string_codes(F, From) }.

instructions([]) --> [].
instructions([I | Is]) --> instruction(I), "\n", !, instructions(Is).

posname(N, [absolute(N, _, _) | _]).
posname(N, [relative(N, _, _, _) | _]).
posname(N, [relative(_, _, _, N) | _]).
posname(N, [between(N, _, _) | _]).
posname(N, [between(_, N, _) | _]).
posname(N, [between(_, _, N) | _]).
posname(N, [_ | Is]) :- posname(N, Is).

% satisfies(Coords, Is) :-
%     absolute(N, X, Y, Is),
%     write(N=[X,Y]),
%     member([N, X, Y], Coords).
% satisfies(Coords, Is) :-
%     relative(N, DX, DY, F, Is),
%     write(N=F+[DX,DY]),
%     member([N, NX, NY], Coords),
%     member([F, FX, FY], Coords),
%     NX #= FX + DX,
%     NY #= FY + DY.
% satisfies(Coords, Is) :-
%     between(N, A, B, Is),
%     write(N=(A+B)/2),
%     member([N, NX, NY], Coords),
%     member([A, AX, AY], Coords),
%     member([B, BX, BY], Coords),
%     NX #= (AX + BX) // 2,
%     NY #= (AY + BY) // 2.
% satisfies(Coords, Is) :-
%     equal(A, B, Is),
%     write(A=B),
%     member([A, X, Y], Coords),
%     member([B, X, Y], Coords).
% satisfies(Coords, Is) :-
%     equal_t(A, B, Is),
%     write(A==B),
%     member([A, X, Y], Coords),
%     member([B, X, Y], Coords).

apply_rule(Coords, absolute(N, X, Y)) :-
    member([N, X, Y], Coords).
apply_rule(Coords, relative(N, DX, DY, F)) :-
    member([N, NX, NY], Coords),
    member([F, FX, FY], Coords),
    NX #= FX + DX,
    NY #= FY + DY.
apply_rule(Coords, between(N, A, B)) :-
    member([N, NX, NY], Coords),
    member([A, AX, AY], Coords),
    member([B, BX, BY], Coords),
    NX #= (AX + BX) // 2,
    NY #= (AY + BY) // 2,
    NX - AX #= BX - NX,
    NY - AY #= BY - NY.
apply_rule(Coords, equal(A, B)) :-
    member([A, X, Y], Coords),
    member([B, X, Y], Coords).
apply_rule(Coords, equal_t(A, B)) :-
    member([A, X, Y], Coords),
    member([B, X, Y], Coords).

print_domain([]) :- write("\n").
print_domain([P | Ps]) :-
    fd_dom(P, S),
    write(S),
    write(" "),
    print_domain(Ps).

coord(N, Coords) :- member([N, X, Y], Coords), [X, Y] ins 10000..20000.

absolute(N, X, Y, Is) :- member(absolute(N, X, Y), Is).
relative(N, X, Y, F, Is) :- member(relative(N, X, Y, F), Is).
between(N, A, B, Is) :- member(between(N, A, B), Is).
between(N, A, B, Is) :- member(between(N, B, A), Is).
equal(A, B, Is) :- between(N, A, C, Is), between(N, B, C, Is), A @< B.
equal(N, M, Is) :- between(N, A, B, Is), between(M, A, B, Is), N @< M.
equal_t(A, D, Is) :- equal(B, C, Is), between(N, A, B, Is), between(N, C, D, Is), A @< D.
equal_t(N, M, Is) :- equal(B, C, Is), between(N, A, B, Is), between(M, C, A, Is), N @< M.
equal_t(N, M, Is) :- equal(B, C, Is), equal(A, D, Is), between(N, A, B, Is), between(M, C, D, Is), N @< M.

rule(absolute(N, X, Y), Is) :- absolute(N, X, Y, Is).
rule(relative(N, X, Y, F), Is) :- relative(N, X, Y, F, Is).
rule(between(N, A, B), Is) :- between(N, A, B, Is).
rule(equal(A, B), Is) :- equal(A, B, Is).
rule(equal(A, B), Is) :- equal_t(A, B, Is).

main :-
    read_stream_to_codes(user_input, Input),
    string_codes(Input, InputCodes),
    phrase(instructions(Is), InputCodes),
    setof(N, posname(N, Is), Ns),
    length(Ns, Nc),
    length(Coords, Nc),
    foreach(member(N, Ns), coord(N, Coords)),
    foreach(rule(Rule, Is), apply_rule(Coords, Rule)),
    member(["X", X, Y], Coords),
    print_domain([X, Y]),
    foreach(labeling([], [X, Y]), (write(X), write(","), write(Y), write("\n"))).
