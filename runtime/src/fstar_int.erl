-module(fstar_int).
-export([to_string/1, of_string/1, abs/1, max/2, min/2]).

-spec to_string(integer()) -> string().
to_string(N) -> integer_to_list(N).

-spec of_string(string()) -> integer().
of_string(S) -> list_to_integer(S).

-spec abs(integer()) -> non_neg_integer().
abs(N) -> erlang:abs(N).

-spec max(integer(), integer()) -> integer().
max(A, B) -> erlang:max(A, B).

-spec min(integer(), integer()) -> integer().
min(A, B) -> erlang:min(A, B).
