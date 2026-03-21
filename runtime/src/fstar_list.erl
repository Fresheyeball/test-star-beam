-module(fstar_list).
-export([map/2, fold_left/3, fold_right/3, filter/2, length/1,
         append/2, rev/1, hd/1, tl/1, mem/2, for_all/2, existsb/2,
         nth/2, zip/2, unzip/1, flatten/1, concat_map/2]).

map(F, L) -> lists:map(F, L).
fold_left(F, Acc, L) -> lists:foldl(fun(X, A) -> F(A, X) end, Acc, L).
fold_right(F, L, Acc) -> lists:foldr(F, L, Acc).
filter(F, L) -> lists:filter(F, L).
length(L) -> erlang:length(L).
append(A, B) -> A ++ B.
rev(L) -> lists:reverse(L).
hd([H | _]) -> H.
tl([_ | T]) -> T.
mem(X, L) -> lists:member(X, L).
for_all(F, L) -> lists:all(F, L).
existsb(F, L) -> lists:any(F, L).
nth(L, N) -> lists:nth(N + 1, L).
zip(A, B) -> lists:zip(A, B).
unzip(L) -> lists:unzip(L).
flatten(L) -> lists:flatten(L).
concat_map(F, L) -> lists:flatmap(F, L).
