-module(enterprise_source_scope).
-moduledoc "Scope passed from authenticated enterprise context to source repositories.".
-export([from_context/1, parts/1]).
-export_type([scope/0]).

-type scope() :: pos_integer() | {binary(), pos_integer()}.

%% Preserve the established integer scope for Application-only callers.
-spec from_context(map()) -> scope().
from_context(#{source_kind := integration_system, source_id := Id}) when
    is_integer(Id), Id > 0
->
    {<<"integration_system">>, Id};
from_context(#{application_id := Id}) when is_integer(Id), Id > 0 ->
    Id.

-spec parts(scope()) -> {binary(), pos_integer()}.
parts(Id) when is_integer(Id), Id > 0 ->
    {<<"application">>, Id};
parts({<<"integration_system">>, Id}) when is_integer(Id), Id > 0 ->
    {<<"integration_system">>, Id}.
