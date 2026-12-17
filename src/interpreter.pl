:- ensure_loaded(parser).
:- ensure_loaded(typechecker).
:- ensure_loaded(environment).
:- ensure_loaded(intrinsics).
:- ensure_loaded(preprocessing).
:- ensure_loaded(repl).
:- ensure_loaded(eval).

interpret_program(EntryPoint, Args) :-
    prompt(_, ''),
    catch(
        try_interpret_program(EntryPoint, Args),
        halt,
        halt(1)
    ).

try_interpret_program(EntryPoint, Args) :-
    import_core_definitions(FreshEnv),
    import_core_module(FreshEnv, NewEnv, Operators), 
    parse_file(EntryPoint, Operators, AST),
    process_definitions(AST, NewEnv, [], FinalEnv),
    typecheck_environment(FinalEnv),
    check_main(FinalEnv, EntryPoint),
    preprocess_env(FinalEnv, PreprocessedEnv),
    init_globals(PreprocessedEnv),
    maplist(atom_chars, Args, ArgStrings),
    global_value(main, Main),
    time(apply_value(Main, ArgStrings, _)).

check_main(Env, _) :-
    get_dict(main, Env, (_, Type, Pos)),
    !,
    check_main_type(Type, Pos).
check_main(_, EntryPoint) :-
    print_error_and_halt(
        pos(EntryPoint, 1, 1),
        'no main function defined (expected main : [String] -> Unit)',
        []
    ).

check_main_type(Type, _) :-
    copy_term(Type, Copy),
    fix_type_signature(Copy, Fixed),
    Fixed = (list(list(adt('Char', []))) -> adt('Unit', [])),
    !.
check_main_type(Type, Pos) :-
    print_type_error(
        Pos,
        'main must have type [String] -> Unit, but has type ~w',
        [type(Type)]
    ).

process_definitions(AST, EnvIn, Program, EnvOut) :-
    add_definitions_to_env(AST, EnvIn, EnvWithDefs, ASTNoDefs),
    add_typedefs_to_env(ASTNoDefs, EnvWithDefs, EnvOut, Program).

import_core_module(Env, NewEnv, Operators) :-
    fix_file_path('modules/Core.ax', File),
    parse_file(File, Core, pos('Core',0,0), [], _, Operators),
    process_definitions(Core, Env, [], NewEnv).
