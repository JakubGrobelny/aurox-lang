:- ensure_loaded(utility).

import_core_definitions(CoreEnv) :-
    dict_create(
        CoreEnv,
        globenv,
        [
            '`types':types{
                'Int'  : (0, builtin),
                'Bool' : (0, builtin),
                'Char' : (0, builtin),
                'Void' : (0, builtin),
                'Float': (0, builtin),
                'Unit' : (0, builtin),
                'Mutable' : (1, builtin),
                'File' : (0, builtin)
            },
            '__add':(
                bfun('__add') at builtin,
                (tuple(2, (adt('Int', []), adt('Int', [])))->adt('Int', [])),
                builtin
            ),
            '__sub':(
                bfun('__sub') at builtin,
                (tuple(2, (adt('Int', []), adt('Int', [])))->adt('Int', [])),
                builtin
            ),
            '__mult':(
                bfun('__mult') at builtin,
                (tuple(2, (adt('Int', []), adt('Int', [])))->adt('Int', [])),
                builtin
            ),
            '__div':(
                bfun('__div') at builtin,
                (tuple(2, (adt('Int', []), adt('Int', [])))->adt('Maybe', [adt('Int', [])])),
                builtin
            ),
            '__mod':(
                bfun('__mod') at builtin,
                (tuple(2, (adt('Int', []), adt('Int', [])))->adt('Maybe', [adt('Int', [])])),
                builtin
            ),
            '__pow':(
                bfun('__pow') at builtin,
                (tuple(2, (adt('Int', []), adt('Int', [])))->adt('Maybe', [adt('Int', [])])),
                builtin
            ),
            '__neg':(
                bfun('__neg') at builtin,
                (adt('Int', [])->adt('Int', [])),
                builtin
            ),
            '__addf':(
                bfun('__add') at builtin,
                (tuple(2, (adt('Float', []), adt('Float', [])))->adt('Float', [])),
                builtin
            ),
            '__subf':(
                bfun('__sub') at builtin,
                (tuple(2, (adt('Float', []), adt('Float', [])))->adt('Float', [])),
                builtin
            ),
            '__multf':(
                bfun('__mult') at builtin,
                (tuple(2, (adt('Float', []), adt('Float', [])))->adt('Float', [])),
                builtin
            ),
            '__divf':(
                bfun('__divf') at builtin,
                (tuple(2, (adt('Float', []), adt('Float', [])))->adt('Float', [])),
                builtin
            ),
            '__powf':(
                bfun('__powf') at builtin,
                (tuple(2, (adt('Float', []), adt('Float', [])))->adt('Float', [])),
                builtin
            ),
            '__negf':(
                bfun('__neg') at builtin,
                (adt('Float', [])->adt('Float', [])),
                builtin
            ),
            '__cmp_less':(
                bfun('__cmp_less') at builtin,
                (tuple(2, (param(a), param(a)))->adt('Bool', [])),
                builtin
            ),
            '__cmp_great':(
                bfun('__cmp_great') at builtin,
                (tuple(2, (param(a), param(a)))->adt('Bool', [])),
                builtin
            ),
            '__cmp_eq':(
                bfun('__cmp_eq') at builtin,
                (tuple(2, (param(a), param(a)))->adt('Bool', [])),
                builtin
            ),
            '__cmp_less_eq':(
                bfun('__cmp_less_eq') at builtin,
                (tuple(2, (param(a), param(a)))->adt('Bool', [])),
                builtin
            ),
            '__cmp_great_eq':(
                bfun('__cmp_great_eq') at builtin,
                (tuple(2, (param(a), param(a)))->adt('Bool', [])),
                builtin
            ),
            '__cmp_neq':(
                bfun('__cmp_neq') at builtin,
                (tuple(2, (param(a), param(a)))->adt('Bool', [])),
                builtin
            ),
            '__not':(
                bfun('__not') at builtin,
                (adt('Bool', [])->adt('Bool', [])),
                builtin
            ),
            '__int_to_float':(
                bfun('__int_to_float') at builtin,
                (adt('Int', [])->adt('Float', [])),
                builtin
            ),
            '__float_to_int':(
                bfun('__float_to_int') at builtin,
                (adt('Float', [])->adt('Int', [])),
                builtin
            ),
            '__show':(
                bfun('__show') at builtin,
                (param(a)->list(adt('Char', []))),
                builtin
            ),
            '__print':(
                bfun('__print') at builtin,
                (list(adt('Char', []))->adt('Unit', [])),
                builtin
            ),
            '__head':(
                bfun('__head') at bultin,
                (list(param(a))->param(a)),
                builtin
            ),
            '__tail':(
                bfun('__tail') at builtin,
                (list(param(a))->list(param(a))),
                builtin
            ),
            '__null':(
                bfun('__null') at builtin,
                (list(param(a))->adt('Bool', [])),
                builtin
            ),
            '__sort':(
                bfun('__sort') at builtin,
                (list(param(a))->list(param(a))),
                builtin
            ),
            '__char_code':(
                bfun('__char_code') at builtin,
                (adt('Char', [])->adt('Int', [])),
                builtin
            ),
            '__exit':(
                bfun('__exit') at builtin,
                (adt('Int', [])->adt('Unit', [])),
                builtin
            ),
            '__make_mut':(
                bfun('__make_mut') at builtin,
                (param(a)->adt('Mutable', [param(a)])),
                builtin
            ),
            '__unwrap_mut':(
                bfun('__unwrap_mut') at builtin,
                (adt('Mutable', [param(a)])->param(a)),
                builtin
            ),
            '__update_mut':(
                bfun('__update_mut') at builtin,
                (
                    tuple(2, (adt('Mutable', [param(a)]), param(a)))
                    ->
                    adt('Unit', [])
                ),
                builtin
            ),
            '__clone':(
                bfun(duplicate_term) at builtin,
                (param(a)->param(a)),
                builtin
            ),
            '__unsafe_unwrap_mut':(
                bfun('__unsafe_unwrap_mut') at builtin,
                (adt('Mutable', [param(a)])->param(a)),
                builtin
            ),
            '__open_file':(
                bfun('__open_file') at builtin,
                (
                    tuple(2, (list(adt('Char', [])), adt('FileMode', [])))
                    ->
                    adt('Either', [list(adt('Char', [])), adt('File', [])])
                ),
                builtin
            ),
            '__close_file':(
                bfun('__close_file') at builtin,
                (adt('File', [])->adt('Unit', [])),
                builtin
            ),
            '__file_write':(
                bfun('__file_write') at builtin,
                (
                    tuple(2, (adt('File', []), list(adt('Char', []))))
                    ->
                    adt('Unit', [])
                ),
                builtin
            ),
            '__file_flush':(
                bfun('__file_flush') at builtin,
                (adt('File', [])->adt('Unit', [])),
                builtin
            ),
            '__file_read_line':(
                bfun('__file_read_line') at builtin,
                (adt('File', [])->adt('Maybe', [list(adt('Char', []))])),
                builtin
            ),
            '__file_read_char':(
                bfun('__file_read_char') at builtin,
                (adt('File', [])->adt('Maybe', [adt('Char', [])])),
                builtin
            ),
            '__file_read_all':(
                bfun('__file_read_all') at builtin,
                (adt('File', [])->list(adt('Char', []))),
                builtin
            ),
            '__file_read_int':(
                bfun('__file_read_int') at builtin,
                (adt('File', [])->adt('Maybe', [adt('Int', [])])),
                builtin
            ),
            '__file_read_float':(
                bfun('__file_read_float') at builtin,
                (adt('File', [])->adt('Maybe', [adt('Float', [])])),
                builtin
            ),
            '__file_eof':(
                bfun('__file_eof') at builtin,
                (adt('File', [])->adt('Bool', [])),
                builtin
            ),
            '__file_exists':(
                bfun('__file_exists') at builtin,
                (list(adt('Char', []))->adt('Bool', [])),
                builtin
            ),
            '__delete_file':(
                bfun('__delete_file') at builtin,
                (
                    list(adt('Char', []))
                    ->
                    adt('Either', [list(adt('Char', [])), adt('Unit', [])])
                ),
                builtin
            ),
            '__dir_exists':(
                bfun('__dir_exists') at builtin,
                (list(adt('Char', []))->adt('Bool', [])),
                builtin
            ),
            '__list_dir':(
                bfun('__list_dir') at builtin,
                (
                    list(adt('Char', []))
                    ->
                    adt(
                        'Either',
                        [list(adt('Char', [])), list(list(adt('Char', [])))]
                    )
                ),
                builtin
            ),
            '__make_dir':(
                bfun('__make_dir') at builtin,
                (
                    list(adt('Char', []))
                    ->
                    adt('Either', [list(adt('Char', [])), adt('Unit', [])])
                ),
                builtin
            ),
            '__make_dir_all':(
                bfun('__make_dir_all') at builtin,
                (
                    list(adt('Char', []))
                    ->
                    adt('Either', [list(adt('Char', [])), adt('Unit', [])])
                ),
                builtin
            ),
            '__delete_dir':(
                bfun('__delete_dir') at builtin,
                (
                    list(adt('Char', []))
                    ->
                    adt('Either', [list(adt('Char', [])), adt('Unit', [])])
                ),
                builtin
            ),
            '__current_dir':(
                bfun('__current_dir') at builtin,
                (adt('Unit', [])->list(adt('Char', []))),
                builtin
            ),
            '__change_dir':(
                bfun('__change_dir') at builtin,
                (
                    list(adt('Char', []))
                    ->
                    adt('Either', [list(adt('Char', [])), adt('Unit', [])])
                ),
                builtin
            ),
            '__join_path':(
                bfun('__join_path') at builtin,
                (
                    tuple(2, (list(adt('Char', [])), list(adt('Char', []))))
                    ->
                    list(adt('Char', []))
                ),
                builtin
            ),
            '__stdin':(
                bfun('__stdin') at builtin,
                (adt('Unit', [])->adt('File', [])),
                builtin
            ),
            '__stdout':(
                bfun('__stdout') at builtin,
                (adt('Unit', [])->adt('File', [])),
                builtin
            ),
            '__stderr':(
                bfun('__stderr') at builtin,
                (adt('Unit', [])->adt('File', [])),
                builtin
            )
        ]
    ).

'__add'((L, R), Res) :-
    Res is L + R.

'__sub'((L, R), Res) :-
    Res is L - R.

'__mult'((L, R), Res) :-
    Res is L * R.

'__div'((_, 0), 'Nothing') :- !.
'__div'((L, R), 'Just'/Res) :-
    Res is L div R.

'__mod'((_, 0), 'Nothing') :- !.
'__mod'((L, R), 'Just'/Res) :-
    Res is L mod R.

'__pow'((_, R), 'Nothing') :-
    R < 0,
    !.
'__pow'((L, R), 'Just'/Res) :-
    Res is L ^ R.

'__powf'((L, R), Res) :-
    Res is L ** R.

'__neg'(N, Res) :-
    Res is -N.

'__divf'((_, 0.0), _) :-
    !,
    throw(runtime_error(division_by_zero)).
'__divf'((L, R), Res) :-
    Res is L / R.

'__cmp_less'((L, R), true) :-
    L @< R,
    !.
'__cmp_less'((_, _), false).

'__cmp_great'((L, R), true) :-
    L @> R,
    !.
'__cmp_great'((_, _), false).

'__cmp_eq'((L, R), true) :-
    L == R,
    !.
'__cmp_eq'((_, _), false).

'__not'(true, false) :- !.
'__not'(false, true).

'__cmp_less_eq'((L, R), true) :-
    L @=< R,
    !.
'__cmp_less_eq'((_, _), false).

'__cmp_great_eq'((L, R), true) :-
    L @>= R,
    !.
'__cmp_great_eq'((_, _), false).

'__cmp_neq'((L, R), true) :-
    \+ L == R,
    !.
'__cmp_neq'((_, _), false).

'__float_to_int'(Float, Int) :-
    Int is truncate(Float).

'__int_to_float'(Int, Float) :-
    Float is float(Int).

'__show'(Val, CharList) :-
    prettify_expr(Val, Prettified),
    term_to_atom(Prettified, Atom),
    atom_chars(Atom, CharList).

'__print'(Chars, unit) :-
    atomic_list_concat(Chars, Str),
    current_output(Out),
    format("~w", [Str]),
    flush_output(Out).

'__head'([X|_], X) :- !.
'__head'([], _) :-
    throw(runtime_error('head: empty list')).

'__tail'([_ | Xs], Xs) :- !.
'__tail'([], _)  :-
    throw(runtime_error('tail: empty list')).

'__null'([], true) :- !.
'__null'(_, false).

'__sort'(Xs, Ys) :-
    msort(Xs, Ys).

'__char_code'(C, Code) :-
    char_code(C, Code).

'__exit'(Code, unit) :-
    halt(Code).

'__make_mut'(Val, 'Mut'/Val).

'__unwrap_mut'('Mut'/Val, Val).

'__update_mut'((Mutable, Val), unit) :-
    setarg(2, Mutable, Val).

'__unsafe_unwrap_mut'('Mut'/Mutable, Mutable).

'__open_file'((PathChars, Mode), Result) :-
    atom_chars(Path, PathChars),
    file_mode(Mode, PrologMode),
    open_file_handle(Path, PrologMode, Result).

file_mode('ReadMode', read).
file_mode('WriteMode', write).
file_mode('AppendMode', append).

open_file_handle(Path, _, Result) :-
    exists_directory(Path),
    !,
    path_error(Path, error(_, context(_, 'Is a directory')), Result).
open_file_handle(Path, Mode, Result) :-
    path_operation(Path, open(Path, Mode, Stream), Stream, Result).

path_operation(Path, Goal, Value, Result) :-
    catch(
        (Goal, Result = 'Right'/Value),
        error(Formal, Context),
        path_error(Path, error(Formal, Context), Result)
    ).

path_error(Path, Error, 'Left'/Msg) :-
    path_error_reason(Path, Error, Reason),
    format(chars(Msg), "~w: ~w", [Path, Reason]).

path_error_reason(_, error(_, context(_, Reason)), Reason) :-
    atom(Reason),
    !.
path_error_reason(Path, error(existence_error(_, _), _), 'Not a directory') :-
    exists_file(Path),
    !.
path_error_reason(_, error(existence_error(_, _), _), Reason) :-
    !,
    Reason = 'No such file or directory'.
path_error_reason(_, error(permission_error(_, _, _), _), Reason) :-
    !,
    Reason = 'Permission denied'.
path_error_reason(_, error(Formal, _), Formal).

file_operation(Goal) :-
    catch(Goal, Error, file_operation_error(Error)).

file_operation_error(error(existence_error(stream, _), _)) :-
    !,
    throw(runtime_error('file is closed')).
file_operation_error(error(permission_error(input, stream, _), _)) :-
    !,
    throw(runtime_error('file is not open for reading')).
file_operation_error(error(permission_error(output, stream, _), _)) :-
    !,
    throw(runtime_error('file is not open for writing')).
file_operation_error(Error) :-
    throw(Error).

'__close_file'(Stream, unit) :-
    is_stream(Stream),
    !,
    close(Stream).
'__close_file'(_, unit).

'__file_write'((Stream, Chars), unit) :-
    string_chars(Str, Chars),
    file_operation(write(Stream, Str)),
    flush_unless_file(Stream).

flush_unless_file(Stream) :-
    stream_property(Stream, file_name(_)),
    !.
flush_unless_file(Stream) :-
    flush_output(Stream).

'__file_flush'(Stream, unit) :-
    file_operation(flush_output(Stream)).

'__file_read_line'(Stream, Result) :-
    file_operation(read_line_to_string(Stream, Line)),
    maybe_line(Line, Result).

maybe_line(end_of_file, 'Nothing') :- !.
maybe_line(Line, 'Just'/Chars) :-
    string_chars(Line, Chars).

'__file_read_char'(Stream, Result) :-
    file_operation(get_char(Stream, Char)),
    maybe_char(Char, Result).

maybe_char(end_of_file, 'Nothing') :- !.
maybe_char(Char, 'Just'/Char).

'__file_read_all'(Stream, Chars) :-
    file_operation(read_string(Stream, _, Str)),
    string_chars(Str, Chars).

'__file_read_int'(Stream, 'Just'/Int) :-
    file_operation(scan_int(Stream, Int)),
    !.
'__file_read_int'(_, 'Nothing').

'__file_read_float'(Stream, 'Just'/Float) :-
    file_operation(scan_float(Stream, Float)),
    !.
'__file_read_float'(_, 'Nothing').

scan_int(Stream, Int) :-
    skip_whitespace(Stream),
    scan_sign(Stream, Sign),
    scan_digits(Stream, Digits),
    Digits \== [],
    number_chars(Abs, Digits),
    Int is Sign * Abs.

scan_float(Stream, Float) :-
    skip_whitespace(Stream),
    scan_sign(Stream, Sign),
    scan_digits(Stream, IntDigits),
    scan_fraction(Stream, FracDigits),
    \+ (IntDigits == [], FracDigits == []),
    scan_exponent(Stream, Exponent),
    default_digits(IntDigits, IntPart),
    default_digits(FracDigits, FracPart),
    append([IntPart, ['.'], FracPart, Exponent], Chars),
    catch(number_chars(Abs, Chars), _, fail),
    Float is Sign * Abs.

skip_whitespace(Stream) :-
    peek_char(Stream, Char),
    Char \== end_of_file,
    char_type(Char, space),
    !,
    get_char(Stream, _),
    skip_whitespace(Stream).
skip_whitespace(_).

scan_sign(Stream, -1) :-
    peek_char(Stream, '-'),
    !,
    get_char(Stream, _).
scan_sign(Stream, 1) :-
    peek_char(Stream, '+'),
    !,
    get_char(Stream, _).
scan_sign(_, 1).

scan_digits(Stream, [Digit | Digits]) :-
    peek_char(Stream, Digit),
    decimal_digit(Digit),
    !,
    get_char(Stream, _),
    scan_digits(Stream, Digits).
scan_digits(_, []).

decimal_digit(Char) :-
    Char \== end_of_file,
    char_code(Char, Code),
    between(0'0, 0'9, Code).

scan_fraction(Stream, Digits) :-
    peek_char(Stream, '.'),
    !,
    get_char(Stream, _),
    scan_digits(Stream, Digits).
scan_fraction(_, []).

scan_exponent(Stream, Exponent) :-
    peek_char(Stream, E),
    memberchk(E, [e, 'E']),
    !,
    get_char(Stream, _),
    scan_sign(Stream, Sign),
    scan_digits(Stream, Digits),
    exponent_chars(Sign, Digits, Exponent).
scan_exponent(_, []).

exponent_chars(_, [], []) :- !.
exponent_chars(1, Digits, [e | Digits]).
exponent_chars(-1, Digits, [e, '-' | Digits]).

default_digits([], ['0']) :- !.
default_digits(Digits, Digits).

'__file_eof'(Stream, true) :-
    file_operation(at_end_of_stream(Stream)),
    !.
'__file_eof'(_, false).

'__file_exists'(PathChars, true) :-
    atom_chars(Path, PathChars),
    exists_file(Path),
    !.
'__file_exists'(_, false).

'__delete_file'(PathChars, Result) :-
    atom_chars(Path, PathChars),
    delete_file_at(Path, Result).

delete_file_at(Path, Result) :-
    exists_directory(Path),
    !,
    path_error(Path, error(_, context(_, 'Is a directory')), Result).
delete_file_at(Path, Result) :-
    path_operation(Path, delete_file(Path), unit, Result).

'__dir_exists'(PathChars, true) :-
    atom_chars(Path, PathChars),
    exists_directory(Path),
    !.
'__dir_exists'(_, false).

'__list_dir'(PathChars, Result) :-
    atom_chars(Path, PathChars),
    path_operation(Path, directory_entries(Path, Entries), Entries, Result).

directory_entries(Path, Entries) :-
    directory_files(Path, Files),
    subtract(Files, ['.', '..'], Names),
    msort(Names, Sorted),
    maplist(atom_chars, Sorted, Entries).

'__make_dir'(PathChars, Result) :-
    atom_chars(Path, PathChars),
    path_operation(Path, make_directory(Path), unit, Result).

'__make_dir_all'(PathChars, Result) :-
    atom_chars(Path, PathChars),
    path_operation(Path, make_directory_path(Path), unit, Result).

'__delete_dir'(PathChars, Result) :-
    atom_chars(Path, PathChars),
    path_operation(Path, delete_directory(Path), unit, Result).

'__current_dir'(_, Chars) :-
    working_directory(Dir, Dir),
    strip_trailing_slash(Dir, Stripped),
    atom_chars(Stripped, Chars).

strip_trailing_slash('/', '/') :- !.
strip_trailing_slash(Dir, Stripped) :-
    atom_concat(Stripped, '/', Dir),
    !.
strip_trailing_slash(Dir, Dir).

'__change_dir'(PathChars, Result) :-
    atom_chars(Path, PathChars),
    path_operation(Path, working_directory(_, Path), unit, Result).

'__join_path'(([], NameChars), NameChars) :- !.
'__join_path'((DirChars, NameChars), PathChars) :-
    atom_chars(Dir, DirChars),
    atom_chars(Name, NameChars),
    directory_file_path(Dir, Name, Path),
    atom_chars(Path, PathChars).

'__stdin'(_, Stream) :-
    stream_property(Stream, alias(user_input)),
    !.

'__stdout'(_, Stream) :-
    stream_property(Stream, alias(user_output)),
    !.

'__stderr'(_, Stream) :-
    stream_property(Stream, alias(user_error)),
    !.

