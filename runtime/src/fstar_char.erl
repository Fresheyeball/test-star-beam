-module(fstar_char).
-export([int_of_char/1, char_of_int/1]).

%% FStar.Char runtime support for star-beam.
%% F* chars are Unicode code points (integers). On BEAM, they arrive
%% as integers from the extracted OCaml → Core Erlang pipeline.

-spec int_of_char(integer()) -> integer().
int_of_char(C) when is_integer(C) -> C.

-spec char_of_int(integer()) -> integer().
char_of_int(I) when is_integer(I) -> I.
