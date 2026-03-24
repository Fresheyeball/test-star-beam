-module(fstar_string).
-export([concat/2, split/2, substring/3, length/1, make/2,
         list_of_string/1, string_of_list/1, lowercase/1, uppercase/1,
         op_hat/2]).

%% All strings are binaries for Elixir interop.
%% Core Erlang string literals are wrapped with list_to_binary at compile time.

%% F* String.concat: separator -> list string -> string (join with separator)
-spec concat(binary(), [binary()]) -> binary().
concat(Sep, Strs) -> iolist_to_binary(lists:join(Sep, Strs)).

%% Binary string append (F*'s ^ operator)
-spec op_hat(binary(), binary()) -> binary().
op_hat(A, B) -> <<A/binary, B/binary>>.

-spec split(binary(), binary()) -> [binary()].
split(Sep, Str) -> binary:split(Str, Sep, [global]).

-spec substring(binary(), non_neg_integer(), non_neg_integer()) -> binary().
substring(Str, Start, Len) ->
    binary:part(Str, Start, Len).

-spec length(binary()) -> non_neg_integer().
length(Str) -> byte_size(Str).

-spec make(non_neg_integer(), char()) -> binary().
make(N, Char) -> binary:copy(<<Char/utf8>>, N).

-spec list_of_string(binary()) -> [char()].
list_of_string(Str) -> unicode:characters_to_list(Str).

-spec string_of_list([char()]) -> binary().
string_of_list(L) -> unicode:characters_to_binary(L).

-spec lowercase(binary()) -> binary().
lowercase(Str) -> string:lowercase(Str).

-spec uppercase(binary()) -> binary().
uppercase(Str) -> string:uppercase(Str).
