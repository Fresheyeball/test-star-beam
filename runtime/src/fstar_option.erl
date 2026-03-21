-module(fstar_option).
-export([is_some/1, is_none/1, get/1, get_or_default/2, map/2, bind/2]).

-export_type([option/1]).

-type option(A) :: {some, A} | none.

-spec is_some(option(_A)) -> boolean().
is_some({some, _}) -> true;
is_some(none) -> false.

-spec is_none(option(_A)) -> boolean().
is_none(none) -> true;
is_none({some, _}) -> false.

-spec get(option(A)) -> A.
get({some, V}) -> V;
get(none) -> erlang:error(fstar_option_get_none).

-spec get_or_default(option(A), A) -> A.
get_or_default({some, V}, _) -> V;
get_or_default(none, D) -> D.

-spec map(fun((A) -> B), option(A)) -> option(B).
map(F, {some, V}) -> {some, F(V)};
map(_, none) -> none.

%% F* Option.bind: option a -> (a -> option b) -> option b
-spec bind(option(A), fun((A) -> option(B))) -> option(B).
bind({some, V}, F) -> F(V);
bind(none, _) -> none.
