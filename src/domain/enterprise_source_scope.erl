-module(enterprise_source_scope).
-moduledoc "Scope passed from authenticated enterprise context to source repositories.".
-export([from_context/1, parts/1]).
-export_type([scope/0]).

-type scope() :: pos_integer() | {binary(), pos_integer()}.

%% Authenticated contexts are always integration systems. The integer scope
%% stays as the stored Application source form consumed by parts/1.
-spec from_context(map()) -> {binary(), pos_integer()}.
from_context(#{source_kind := integration_system, source_id := Id}) when
    is_integer(Id), Id > 0
->
    {<<"integration_system">>, Id}.

-spec parts(scope()) -> {binary(), pos_integer()}.
parts(Id) when is_integer(Id), Id > 0 ->
    {<<"application">>, Id};
parts({<<"integration_system">>, Id}) when is_integer(Id), Id > 0 ->
    {<<"integration_system">>, Id}.
