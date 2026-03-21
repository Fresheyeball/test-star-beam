-module(fstar_string).
-export([concat/2, split/2, substring/3, length/1, make/2,
         list_of_string/1, string_of_list/1, lowercase/1, uppercase/1]).

concat(A, B) when is_binary(A), is_binary(B) -> <<A/binary, B/binary>>;
concat(A, B) when is_list(A), is_list(B) -> A ++ B;
concat(A, B) ->
    ABin = iolist_to_binary(A),
    BBin = iolist_to_binary(B),
    <<ABin/binary, BBin/binary>>.

split(Sep, Str) -> string:split(Str, Sep, all).

substring(Str, Start, Len) when is_binary(Str) ->
    binary:part(Str, Start, Len);
substring(Str, Start, Len) when is_list(Str) ->
    lists:sublist(Str, Start + 1, Len).

length(Str) when is_binary(Str) -> byte_size(Str);
length(Str) when is_list(Str) -> erlang:length(Str).

make(N, Char) -> lists:duplicate(N, Char).

list_of_string(Str) when is_binary(Str) -> binary_to_list(Str);
list_of_string(Str) when is_list(Str) -> Str.

string_of_list(L) -> L.

lowercase(Str) -> string:lowercase(Str).
uppercase(Str) -> string:uppercase(Str).
