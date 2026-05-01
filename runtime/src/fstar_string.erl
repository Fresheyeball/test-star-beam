-module(fstar_string).
-export([concat/2, split/2, substring/3, length/1, make/2,
         list_of_string/1, string_of_list/1, lowercase/1, uppercase/1,
         op_hat/2, index_of/2, starts_with/2, slice/3,
         to_integer/1]).

%% All strings are binaries for Elixir interop.
%% Core Erlang string literals are wrapped with list_to_binary at compile time.

%% F* String.concat: separator -> list string -> string (join with separator)
-spec concat(binary(), [binary()]) -> binary().
concat(Sep, Strs) -> iolist_to_binary(lists:join(Sep, Strs)).

%% Binary string append (F*'s ^ operator)
-spec op_hat(binary(), binary()) -> binary().
op_hat(A, B) -> <<A/binary, B/binary>>.

%% F* String.split: list char -> string -> list string
%% Separators come as a list of char codes from F* extraction
-spec split([char()] | binary(), binary()) -> [binary()].
split(Seps, Str) when is_list(Seps) ->
    Patterns = [<<C/utf8>> || C <- Seps],
    binary:split(Str, Patterns, [global]);
split(Sep, Str) when is_binary(Sep) ->
    binary:split(Str, Sep, [global]).

-spec substring(binary(), non_neg_integer(), non_neg_integer()) -> binary().
substring(Str, Start, Len) ->
    binary:part(Str, Start, Len).

-spec length(binary()) -> non_neg_integer().
length(Str) -> byte_size(Str).

-spec make(non_neg_integer(), char()) -> binary().
make(N, Char) -> binary:copy(<<Char/utf8>>, N).

%% F* `list_of_string` returns a list of codepoints. We accept any binary,
%% not just well-formed UTF-8, because security-validation callers (e.g.
%% bash injection scanners) must inspect arbitrary byte sequences without
%% crashing. Invalid UTF-8 bytes are surfaced as their raw integer values.
-spec list_of_string(binary()) -> [char()].
list_of_string(Str) ->
    case unicode:characters_to_list(Str) of
        L when is_list(L) -> L;
        _ -> binary_to_list(Str)
    end.

-spec string_of_list([char()]) -> binary().
string_of_list(L) -> unicode:characters_to_binary(L).

-spec lowercase(binary()) -> binary().
lowercase(Str) -> string:lowercase(Str).

-spec uppercase(binary()) -> binary().
uppercase(Str) -> string:uppercase(Str).

%% Find index of first occurrence of pattern in string, or -1
-spec index_of(binary(), binary()) -> integer().
index_of(Pattern, Str) ->
    case binary:match(Str, Pattern) of
        {Pos, _} -> Pos;
        nomatch -> -1
    end.

%% Check if string starts with prefix
-spec starts_with(binary(), binary()) -> boolean().
starts_with(Str, Prefix) ->
    PLen = byte_size(Prefix),
    case Str of
        <<Prefix:PLen/binary, _/binary>> -> true;
        _ -> false
    end.

%% Slice from Start to End (0-based, exclusive end). Negative End = from end.
-spec slice(binary(), integer(), integer()) -> binary().
slice(Str, Start, End) when End < 0 ->
    Len = byte_size(Str),
    ActualEnd = max(0, Len + End),
    slice(Str, Start, ActualEnd);
slice(Str, Start, End) ->
    Len = max(0, End - Start),
    binary:part(Str, Start, min(Len, byte_size(Str) - Start)).

%% Safe string to integer conversion; returns {some, N} or none
-spec to_integer(binary()) -> {some, integer()} | none.
to_integer(Str) ->
    try
        N = binary_to_integer(Str),
        {some, N}
    catch _:_ ->
        none
    end.
