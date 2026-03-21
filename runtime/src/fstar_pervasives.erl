-module(fstar_pervasives).
-export([fst/1, snd/1, failwith/1, string_of_int/1, string_of_bool/1]).

fst({A, _}) -> A.
snd({_, B}) -> B.

failwith(Msg) -> erlang:error({fstar_failwith, Msg}).

string_of_int(N) -> integer_to_list(N).

string_of_bool(true) -> "true";
string_of_bool(false) -> "false".
