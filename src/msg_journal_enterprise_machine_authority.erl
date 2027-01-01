-module(msg_journal_enterprise_machine_authority).
-moduledoc "Narrow producer-side authority projection for the independent Journal wire.".
-export([from_witness/1]).

%% The verified Backend witness also contains local credential binding/grant
%% details and a canonical-request hash. The Journal has no contract for these
%% Backend-only atoms (and its safe ETF reader need not know them). Keep the
%% exact credential epoch, opaque key/grant digest, revision fences and nonce,
%% signed time and message fingerprint. Senders separately add the exact
%% resource revisions and receipt/response required for each machine command.
-spec from_witness(map()) -> map().
from_witness(Witness) ->
    maps:with(
        [nonce_epoch, grant_key, grant_digest, authority_revisions,
         credential_domain, organization_id, organization_selection,
         nonce_key, signed_at_ms, message_fingerprint],
        Witness
    ).
