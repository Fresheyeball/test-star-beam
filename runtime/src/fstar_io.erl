-module(fstar_io).
-export([print_string/1, print_newline/1, print_int/1, debug/1]).

print_string(S) ->
    io:put_chars(S),
    ok.

print_newline(_Unit) ->
    io:put_chars("\n"),
    ok.

print_int(N) ->
    io:put_chars(integer_to_list(N)),
    ok.

debug(Term) ->
    io:format("~p~n", [Term]),
    ok.
