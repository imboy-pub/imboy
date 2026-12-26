-module(talk_record_client_audio_repo).
-moduledoc "Read-only exact assembly source metadata; never accepts a URL, path or storage location.".
-export([
    active_epoch_tx/3,
    run_identity_tx/4,
    assembly_tx/2,
    artifact_tx/3,
    consent_tx/4,
    source_authority_tx/2
]).

%% Reuse the caller's transaction even when device and epoch caches are cold.
%% A missing epoch row starts at 1, matching auth_session_ds:current_epoch/1.
active_epoch_tx(C, Uid, Did) when is_integer(Uid), Uid > 0, is_binary(Did), byte_size(Did) > 0 ->
    Sql = <<
        "SELECT CASE WHEN e.user_id IS NULL THEN 1 ELSE e.epoch END AS epoch"
        " FROM public.user_device d LEFT JOIN public.user_auth_epoch e ON e.user_id=d.user_id"
        " WHERE d.status=1 AND d.user_id=$1 AND d.device_id=$2"
    >>,
    case one(C, Sql, [Uid, Did]) of
        {ok, #{<<"epoch">> := Epoch}} when is_integer(Epoch), Epoch >= 1 -> {ok, Epoch};
        _ -> {error, audio_source_denied}
    end.

run_identity_tx(C, Rid, Jid, RunId) ->
    one(
        C,
        <<
            "SELECT actor_user_id,device_session_id FROM talk_record_client_run"
            " WHERE record_id=$1 AND job_id=$2 AND id=$3"
        >>,
        [Rid, Jid, RunId]
    ).

assembly_tx(C, Rid) ->
    one(
        C,
        <<
            "SELECT manifest_hash,segments,total_duration_ms,audio_attachment_id"
            " FROM talk_record_assembly WHERE record_id=$1"
        >>,
        [Rid]
    ).

artifact_tx(C, Rid, Aid) ->
    %% no-backend-ffmpeg V1：读取合同 = "当前 assembly 已成功验证并发布
    %% 的音频"——audio_attachment_id 即客户端直传成品附件（无 derived_write
    %% 行），锚定 assemble job succeeded；不再 JOIN attachment_derived_write。
    one(
        C,
        <<
            "SELECT a.id,a.size,a.file_hash256,a.mime_type,a.cipher,a.lifecycle_state,"
            " 'complete' AS write_state,r.state AS ref_state,r.role AS ref_role,"
            " (r.lease_until IS NULL OR r.lease_until>clock_timestamp()) AS reference_valid,"
            " EXISTS(SELECT 1 FROM enterprise_attachment_retention e WHERE e.attachment_id=a.id"
            " AND e.purge_state='purged') AS governance_purged"
            " FROM attachment a"
            " JOIN talk_record_assembly m ON m.record_id=$1 AND m.audio_attachment_id=a.id"
            " JOIN talk_record_job j ON j.record_id=$1 AND j.kind='assemble'"
            " AND j.state='succeeded'"
            " JOIN talk_record_attachment_ref r ON r.attachment_id=a.id AND r.record_id=$1"
            " AND r.role='transcoded_audio' AND r.business_key='assembly:transcoded_audio:'||a.id::text"
            " WHERE a.id=$2 AND a.scope='talk_record' AND a.scope_ref=$1::text"
            " AND a.status=1 AND a.lifecycle_state='live'"
        >>,
        [Rid, Aid]
    ).

consent_tx(C, Uid, Run, Kind) ->
    one(
        C,
        <<
            "SELECT id FROM talk_record_consent_event WHERE id=$1 AND record_id=$2 AND actor_id=$3"
            " AND kind='processing_opt_in' AND policy_version=$4 AND processor_config_version=$5"
            " AND processing_mode=$6 FOR SHARE"
        >>,
        [
            maps:get(<<"consent_event_id">>, Run),
            maps:get(<<"record_id">>, Run),
            Uid,
            maps:get(<<"policy_version">>, Run),
            maps:get(<<"config_version">>, Run),
            Kind
        ]
    ).

one(C, Sql, Args) ->
    case elib_pg:query(C, Sql, Args) of
        {ok, [R]} -> {ok, R};
        {ok, []} -> {error, audio_source_denied};
        _ -> {error, audio_source_denied}
    end.

source_authority_tx(C, #{rid := Rid, jid := Jid, run_id := RunId, seq := 0}) ->
    case talk_record_provider_repo:origin_tx(C, Rid, Jid, RunId) of
        {ok, #{<<"cancelled_at">> := null} = T} ->
            A = talk_record_client_gate:json(maps:get(<<"assembly">>, T)),
            Profile = talk_record_client_gate:json(maps:get(<<"request_profile">>, T)),
            Request = maps:get(<<"request">>, Profile),
            {ok, (maps:merge(T, Request))#{
                <<"run_id">> => maps:get(<<"source_run_id">>, T),
                %% jsonb 列经 epgsql 返回原始 binary——回填解码后的 profile，
                %% 否则 audio_contract:task/6 的 profile_rate 收到 binary 即
                %% profile_policy_invalid（源 URL 签发全链 409）。
                <<"request_profile">> => Profile,
                <<"attachment_id">> => maps:get(<<"id">>, A),
                <<"attachment_hash">> => maps:get(<<"sha256">>, A),
                <<"manifest_hash">> => maps:get(<<"input_manifest_hash">>, T),
                <<"content_revision">> => maps:get(<<"input_content_revision">>, T),
                <<"transcript_version">> => maps:get(<<"input_transcript_version">>, T)
            }};
        _ ->
            {error, audio_source_denied}
    end;
source_authority_tx(_, _) ->
    {error, audio_source_denied}.
