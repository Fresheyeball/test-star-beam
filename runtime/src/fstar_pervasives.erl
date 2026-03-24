-module(fstar_pervasives).
-export([fst/1, snd/1, failwith/1, string_of_int/1, string_of_bool/1, id/1]).

-spec fst({A, _B}) -> A.
fst({A, _}) -> A.

-spec snd({_A, B}) -> B.
snd({_, B}) -> B.

-spec failwith(term()) -> no_return().
failwith(Msg) -> erlang:error({fstar_failwith, Msg}).

-spec string_of_int(integer()) -> binary().
string_of_int(N) -> integer_to_binary(N).

-spec string_of_bool(boolean()) -> binary().
string_of_bool(true) -> <<"true">>;
string_of_bool(false) -> <<"false">>.

-spec id(A) -> A.
id(X) -> X.
