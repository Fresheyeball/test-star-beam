-module(fstar_map).
-export([empty/0, add/3, find/2, mem/2, remove/2,
         keys/1, values/1, fold/3, size/1, to_list/1, from_list/1]).

empty() -> #{}.

add(K, V, M) -> maps:put(K, V, M).

find(K, M) ->
    case maps:find(K, M) of
        {ok, V} -> {some, V};
        error -> none
    end.

mem(K, M) -> maps:is_key(K, M).

remove(K, M) -> maps:remove(K, M).

keys(M) -> maps:keys(M).

values(M) -> maps:values(M).

fold(F, M, Acc) -> maps:fold(fun(K, V, A) -> F(K, V, A) end, Acc, M).

size(M) -> maps:size(M).

to_list(M) -> maps:to_list(M).

from_list(L) -> maps:from_list(L).
