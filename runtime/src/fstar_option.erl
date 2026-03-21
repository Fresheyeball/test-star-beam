-module(fstar_option).
-export([is_some/1, is_none/1, get/1, get_or_default/2, map/2, bind/2]).

is_some({some, _}) -> true;
is_some(none) -> false.

is_none(none) -> true;
is_none({some, _}) -> false.

get({some, V}) -> V;
get(none) -> erlang:error(fstar_option_get_none).

get_or_default({some, V}, _) -> V;
get_or_default(none, D) -> D.

map(F, {some, V}) -> {some, F(V)};
map(_, none) -> none.

bind(F, {some, V}) -> F(V);
bind(_, none) -> none.
