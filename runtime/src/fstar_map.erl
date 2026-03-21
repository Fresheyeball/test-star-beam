-module(fstar_map).
-export([empty/0, add/3, find/2, mem/2, remove/2,
         keys/1, values/1, fold/3, size/1, to_list/1, from_list/1]).

-spec empty() -> map().
empty() -> #{}.

-spec add(term(), term(), map()) -> map().
add(K, V, M) -> maps:put(K, V, M).

-spec find(term(), map()) -> fstar_option:option(term()).
find(K, M) ->
    case maps:find(K, M) of
        {ok, V} -> {some, V};
        error -> none
    end.

-spec mem(term(), map()) -> boolean().
mem(K, M) -> maps:is_key(K, M).

-spec remove(term(), map()) -> map().
remove(K, M) -> maps:remove(K, M).

-spec keys(map()) -> [term()].
keys(M) -> maps:keys(M).

-spec values(map()) -> [term()].
values(M) -> maps:values(M).

%% F* Map.fold: (key -> value -> acc -> acc) -> map -> acc -> acc
-spec fold(fun((term(), term(), Acc) -> Acc), map(), Acc) -> Acc.
fold(F, M, Acc) -> maps:fold(fun(K, V, A) -> F(K, V, A) end, Acc, M).

-spec size(map()) -> non_neg_integer().
size(M) -> maps:size(M).

-spec to_list(map()) -> [{term(), term()}].
to_list(M) -> maps:to_list(M).

-spec from_list([{term(), term()}]) -> map().
from_list(L) -> maps:from_list(L).
