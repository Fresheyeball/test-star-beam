-module(fstar_int).
-export([to_string/1, of_string/1, abs/1, max/2, min/2]).

to_string(N) -> integer_to_list(N).

of_string(S) when is_list(S) -> list_to_integer(S);
of_string(S) when is_binary(S) -> binary_to_integer(S).

abs(N) -> erlang:abs(N).

max(A, B) -> erlang:max(A, B).

min(A, B) -> erlang:min(A, B).
