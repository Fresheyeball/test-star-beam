-module(fstar_io).
-export([print_string/1, print_newline/1, print_int/1, debug/1]).

-spec print_string(string()) -> ok.
print_string(S) ->
    io:put_chars(S),
    ok.

-spec print_newline(term()) -> ok.
print_newline(_Unit) ->
    io:put_chars("\n"),
    ok.

-spec print_int(integer()) -> ok.
print_int(N) ->
    io:put_chars(integer_to_list(N)),
    ok.

-spec debug(term()) -> ok.
debug(Term) ->
    io:format("~p~n", [Term]),
    ok.
