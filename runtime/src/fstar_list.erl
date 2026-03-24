-module(fstar_list).
-compile({no_auto_import,[length/1]}).
-export([map/2, fold_left/3, fold_right/3, filter/2, length/1,
         append/2, rev/1, hd/1, tl/1, mem/2, for_all/2, existsb/2,
         nth/2, zip/2, unzip/1, flatten/1, concat_map/2,
         find_index/2, sort_by/2, count/2, drop/2, take/2, join/2,
         min_element/1]).

-spec map(fun((A) -> B), [A]) -> [B].
map(F, L) -> lists:map(F, L).

-spec fold_left(fun((Acc, A) -> Acc), Acc, [A]) -> Acc.
fold_left(F, Acc, L) -> lists:foldl(fun(X, A) -> F(A, X) end, Acc, L).

-spec fold_right(fun((A, Acc) -> Acc), [A], Acc) -> Acc.
fold_right(F, L, Acc) -> lists:foldr(F, Acc, L).

-spec filter(fun((A) -> boolean()), [A]) -> [A].
filter(F, L) -> lists:filter(F, L).

-spec length([_A]) -> non_neg_integer().
length(L) -> erlang:length(L).

-spec append([A], [A]) -> [A].
append(A, B) -> A ++ B.

-spec rev([A]) -> [A].
rev(L) -> lists:reverse(L).

-spec hd([A, ...]) -> A.
hd([H | _]) -> H.

-spec tl([A, ...]) -> [A].
tl([_ | T]) -> T.

-spec mem(A, [A]) -> boolean().
mem(X, L) -> lists:member(X, L).

-spec for_all(fun((A) -> boolean()), [A]) -> boolean().
for_all(F, L) -> lists:all(F, L).

-spec existsb(fun((A) -> boolean()), [A]) -> boolean().
existsb(F, L) -> lists:any(F, L).

-spec nth([A], non_neg_integer()) -> A.
nth(L, N) -> lists:nth(N + 1, L).

-spec zip([A], [B]) -> [{A, B}].
zip(A, B) -> lists:zip(A, B).

-spec unzip([{A, B}]) -> {[A], [B]}.
unzip(L) -> lists:unzip(L).

-spec flatten([[A]]) -> [A].
flatten(L) -> lists:flatten(L).

-spec concat_map(fun((A) -> [B]), [A]) -> [B].
concat_map(F, L) -> lists:flatmap(F, L).

-spec find_index(fun((A) -> boolean()), [A]) -> {some, non_neg_integer()} | none.
find_index(F, L) -> find_index(F, L, 0).
find_index(_, [], _) -> none;
find_index(F, [H | T], I) ->
    case F(H) of
        true -> {some, I};
        false -> find_index(F, T, I + 1)
    end.

-spec sort_by(fun((A) -> term()), [A]) -> [A].
sort_by(F, L) -> lists:sort(fun(A, B) -> F(A) =< F(B) end, L).

-spec count(fun((A) -> boolean()), [A]) -> non_neg_integer().
count(F, L) -> erlang:length(lists:filter(F, L)).

-spec drop(non_neg_integer(), [A]) -> [A].
drop(N, L) -> lists:nthtail(min(N, erlang:length(L)), L).

-spec take(non_neg_integer(), [A]) -> [A].
take(N, L) -> lists:sublist(L, N).

-spec join(binary(), [binary()]) -> binary().
join(Sep, L) -> iolist_to_binary(lists:join(Sep, L)).

-spec min_element([A]) -> A.
min_element([H | T]) -> lists:foldl(fun erlang:min/2, H, T).
