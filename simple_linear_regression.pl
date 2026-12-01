:- initialization(main, main).

sum_list([], 0).
sum_list([H|T], Sum) :-
    sum_list(T, Rest),
    Sum is H + Rest.

mean(List, Mean) :-
    length(List, N),
    N > 0,
    sum_list(List, Sum),
    Mean is Sum / N.

sum_sq_diff([], _, 0).
sum_sq_diff([H|T], Mean, SumSq) :-
    sum_sq_diff(T, Mean, Rest),
    D is H - Mean,
    SumSq is Rest + D * D.

sum_cross_diff([], [], _, _, 0).
sum_cross_diff([X|Xs], [Y|Ys], MeanX, MeanY, SumCross) :-
    sum_cross_diff(Xs, Ys, MeanX, MeanY, Rest),
    SumCross is Rest + (X - MeanX) * (Y - MeanY).

split_points([], [], []).
split_points([point(X, Y)|T], [X|Xs], [Y|Ys]) :-
    split_points(T, Xs, Ys).

fit_linear_regression(Points, model(B0, B1, R2, MSE, RMSE)) :-
    length(Points, N),
    (   N < 2
    ->  throw(error(domain_error(at_least_two_points, N), fit_linear_regression/2))
    ;   true
    ),
    split_points(Points, Xs, Ys),
    mean(Xs, MeanX),
    mean(Ys, MeanY),
    sum_sq_diff(Xs, MeanX, Sxx),
    (   abs(Sxx) < 1.0e-12
    ->  throw(error(evaluation_error(zero_variance_in_x), fit_linear_regression/2))
    ;   true
    ),
    sum_sq_diff(Ys, MeanY, Syy),
    sum_cross_diff(Xs, Ys, MeanX, MeanY, Sxy),
    B1 is Sxy / Sxx,
    B0 is MeanY - B1 * MeanX,
    compute_sse(Points, B0, B1, SSE),
    MSE is SSE / N,
    RMSE is sqrt(MSE),
    (   abs(Syy) < 1.0e-12
    ->  R2 is 1.0
    ;   R2 is 1.0 - SSE / Syy
    ).

compute_sse([], _, _, 0).
compute_sse([point(X, Y)|T], B0, B1, SSE) :-
    compute_sse(T, B0, B1, Rest),
    YHat is B0 + B1 * X,
    Err is Y - YHat,
    SSE is Rest + Err * Err.

predict(model(B0, B1, _, _, _), X, YHat) :-
    YHat is B0 + B1 * X.

load_points(File, Points) :-
    setup_call_cleanup(
        open(File, read, Stream),
        read_point_lines(Stream, Points),
        close(Stream)
    ).

read_point_lines(Stream, Points) :-
    read_line_to_string(Stream, Line),
    (   Line == end_of_file
    ->  Points = []
    ;   parse_point_line(Line, MaybePoint),
        read_point_lines(Stream, Rest),
        (   MaybePoint = some(P)
        ->  Points = [P|Rest]
        ;   Points = Rest
        )
    ).

parse_point_line(Line, MaybePoint) :-
    split_string(Line, " \t\r", " \t\r", Parts),
    (   Parts == []
    ->  MaybePoint = none
    ;   Parts = [First|_],
        sub_string(First, 0, 1, _, "#")
    ->  MaybePoint = none
    ;   Parts = [XStr, YStr|_],
        number_string(X, XStr),
        number_string(Y, YStr)
    ->  MaybePoint = some(point(X, Y))
    ;   throw(error(syntax_error(invalid_data_line(Line)), parse_point_line/2))
    ).

run_test(Name, Points, TestXs) :-
    format('=== ~w ===~n', [Name]),
    format('Data points: ~w~n', [Points]),
    fit_linear_regression(Points, Model),
    Model = model(B0, B1, R2, MSE, RMSE),
    format('Equation:    y = ~4f + ~4f * x~n', [B0, B1]),
    format('R^2:         ~6f~n', [R2]),
    format('MSE:         ~6f~n', [MSE]),
    format('RMSE:        ~6f~n', [RMSE]),
    print_predictions(TestXs, Model),
    nl.

print_predictions([], _).
print_predictions([X|Xs], Model) :-
    predict(Model, X, YHat),
    format('Predict(x=~w) = ~4f~n', [X, YHat]),
    print_predictions(Xs, Model).

main :-
    current_prolog_flag(argv, Argv),
    (   Argv = [File|_]
    ->  true
    ;   File = 'data.txt'
    ),
    load_points(File, Points),
    format(atom(Label), 'Dataset from ~w', [File]),
    run_test(Label, Points, [6, 10]).
