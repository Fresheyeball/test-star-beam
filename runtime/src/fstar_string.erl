-module(fstar_string).
-export([concat/2, split/2, substring/3, length/1, make/2,
         list_of_string/1, string_of_list/1, lowercase/1, uppercase/1,
         op_hat/2]).

%% All strings are charlists (Erlang strings) for consistency with
%% Core Erlang string literals and erlang:integer_to_list/1 output.

%% F* String.concat: separator -> list string -> string (join with separator)
-spec concat(string(), [string()]) -> string().
concat(Sep, Strs) -> lists:flatten(lists:join(Sep, Strs)).

%% Binary string append (F*'s ^ operator)
-spec op_hat(string(), string()) -> string().
op_hat(A, B) -> A ++ B.

-spec split(string(), string()) -> [string()].
split(Sep, Str) -> string:split(Str, Sep, all).

-spec substring(string(), non_neg_integer(), non_neg_integer()) -> string().
substring(Str, Start, Len) ->
    lists:sublist(Str, Start + 1, Len).

-spec length(string()) -> non_neg_integer().
length(Str) -> erlang:length(Str).

-spec make(non_neg_integer(), char()) -> string().
make(N, Char) -> lists:duplicate(N, Char).

-spec list_of_string(string()) -> [char()].
list_of_string(Str) -> Str.

-spec string_of_list([char()]) -> string().
string_of_list(L) -> L.

-spec lowercase(string()) -> string().
lowercase(Str) -> string:lowercase(Str).

-spec uppercase(string()) -> string().
uppercase(Str) -> string:uppercase(Str).
