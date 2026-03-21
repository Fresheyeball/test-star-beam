-module(fstar_list).
-export([map/2, fold_left/3, fold_right/3, filter/2, length/1,
         append/2, rev/1, hd/1, tl/1, mem/2, for_all/2, existsb/2,
         nth/2, zip/2, unzip/1, flatten/1, concat_map/2]).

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
