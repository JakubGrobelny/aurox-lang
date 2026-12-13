:- ensure_loaded(utility).

eval(_-Xs, id(Var), Val) :-
    member(Var:Val, Xs),
    !.
eval(_-LocEnv, id(Var), Val) :-
    is_dict(LocEnv),
    get_dict(Var, LocEnv, Val),
    !.
eval(GlobEnv-_, id(Var), Res) :-
    !,
    eval(GlobEnv, id(Var), Res).
eval(globals, id(Var), Res) :-
    !,
    global_value(Var, Val),
    Res = Val.
eval(_, Val, Val) :-
    atomic(Val),
    !.
eval(_, bfun(Fun), bfun(Fun)) :- !.
eval(Env, app(F, Arg), Res) :-
    !,
    eval(Env, Arg, ArgVal),
    eval(Env, F, FVal),
    apply_value(FVal, ArgVal, Res).
eval(Env, pmatch(Expr, Cases), Res) :-
    !,
    eval(Env, Expr, ExprVal),
    eval_pattern_matching(Env, ExprVal, Cases, Res).
eval(_, closure(Param, Env, Expr), closure(Param, Env, Expr)) :- !.
eval(Env, Cons/Arg, Cons/ArgVal) :-
    !,
    eval(Env, Arg, ArgVal).
eval(Env, if(Cond, Cons, Alt), Res) :-
    !,
    eval(Env, Cond, CondVal),
    eval_if(Env, CondVal, Cons, Alt, Res).
eval(Env, or(Lhs, Rhs), Val) :-
    !,
    eval(Env, Lhs, LVal),
    eval_or(Env, LVal, Rhs, Val).
eval(Env, and(Lhs, Rhs), Val) :-
    !,
    eval(Env, Lhs, LVal),
    eval_and(Env, LVal, Rhs, Val).
eval(Env, lambda(Param, Expr), closure(Param, Env, Expr)) :- !.
eval(Env, let(Var, Val, Expr), Res) :-
    !,
    eval(Env, Val, ValV),
    eval(Env-[Var:ValV], Expr, Res).
eval(Env, letrec(Var, Val, Expr), Res) :-
    !,
    RecEnv = Env-[Var:ValV],
    eval(RecEnv, Val, ValV),
    eval(RecEnv, Expr, Res).
eval(Env, [H | T], [HVal | TVal]) :-
    !,
    eval(Env, H, HVal),
    eval(Env, T, TVal).
eval(Env, (Fst, Snd), (FstVal, SndVal)) :-
    !,
    eval(Env, Fst, FstVal),
    eval(Env, Snd, SndVal).
eval(Env, (Expr;Exprs), Res) :-
    !,
    eval(Env, Expr, _),
    eval(Env, Exprs, Res).
eval(_, Val, Val).

apply_value(bfun(Fun), ArgVal, Res) :-
    !,
    call(Fun, ArgVal, Res).
apply_value(closure('_', CEnv, Body), _, Res) :-
    !,
    eval(CEnv, Body, Res).
apply_value(closure(Param, CEnv, Body), ArgVal, Res) :-
    eval(CEnv-[Param:ArgVal], Body, Res).

init_globals(Env) :-
    dict_pairs(Env, Tag, Pairs),
    pairs_to_cells(Pairs, Cells),
    dict_pairs(Globals, Tag, Cells),
    nb_setval(aurox_globals, Globals),
    force_globals(Pairs).

pairs_to_cells([], []) :- !.
pairs_to_cells([Var-Expr | Pairs], [Var-global(unevaluated(Expr)) | Cells]) :-
    pairs_to_cells(Pairs, Cells).

force_globals([]) :- !.
force_globals([Var-_ | Pairs]) :-
    global_value(Var, _),
    force_globals(Pairs).

global_value(Var, Val) :-
    nb_getval(aurox_globals, Globals),
    get_dict(Var, Globals, Cell),
    force_global(Cell, Val).

force_global(global(value(Val)), Val) :- !.
force_global(Cell, Val) :-
    arg(1, Cell, unevaluated(Expr)),
    eval(globals, Expr, Res),
    !,
    nb_setarg(1, Cell, value(Res)),
    arg(1, Cell, value(Val)).

eval_pattern_matching(_, Val, [], _) :-
    !,
    atomic_list_concat(
        ['Non-exhaustive pattern matching! (No match for value', Val, ')!'], 
        Msg
    ),
    throw(runtime_error(Msg)).
eval_pattern_matching(Env, Val, [case(Predicate, Expr) | _], Res) :-
    Goal =.. [Predicate, Val, Substitutions],
    call(Goal),
    !,
    eval(Env-Substitutions, Expr, Res).
eval_pattern_matching(Env, Val, [_ | Ps], Res) :-
    eval_pattern_matching(Env, Val, Ps, Res).

eval_and(_, false, _, false) :- !.
eval_and(Env, true, Rhs, Val) :-
    eval(Env, Rhs, Val).

eval_or(_, true, _, true) :- !.
eval_or(Env, false, Rhs, Val) :-
    eval(Env, Rhs, Val).

eval_if(Env, true, Cons, _, Res) :-
    !,
    eval(Env, Cons, Res).
eval_if(Env, false, _, Alt, Res) :-
    eval(Env, Alt, Res).
