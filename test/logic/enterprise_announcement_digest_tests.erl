-module(enterprise_announcement_digest_tests).

-include_lib("eunit/include/eunit.hrl").

fingerprint_is_stable_for_equivalent_normalized_content_test() ->
    Target = {group, 9007199254740993},
    Content = content(),
    {ok, Digest} = enterprise_announcement_digest:digest(Target, Content),
    ?assertEqual(32, byte_size(Digest)),
    ?assertEqual(
        {ok, Digest},
        enterprise_announcement_digest:digest(
            Target, maps:from_list(lists:reverse(maps:to_list(Content)))
        )
    ).

each_semantic_field_and_exact_target_changes_fingerprint_test() ->
    Target = {group, 9007199254740993},
    Content = content(),
    Original = enterprise_announcement_digest:digest(Target, Content),
    Changed = [
        enterprise_announcement_digest:digest({group, 9007199254740994}, Content),
        enterprise_announcement_digest:digest({channel, 9007199254740993}, Content),
        enterprise_announcement_digest:digest(Target, Content#{title => <<"Other title">>}),
        enterprise_announcement_digest:digest(Target, Content#{body => <<"Other body">>}),
        enterprise_announcement_digest:digest(Target, Content#{
            url => <<"https://oa.example/other">>
        }),
        enterprise_announcement_digest:digest(Target, Content#{important => true})
    ],
    lists:foreach(fun({ok, _} = Result) -> ?assertNotEqual(Original, Result) end, Changed).

invalid_target_or_input_type_test() ->
    ?assertEqual(
        {error, non_canonical}, enterprise_announcement_digest:digest({personal, 10}, content())
    ),
    ?assertEqual(
        {error, non_canonical}, enterprise_announcement_digest:digest({channel, 0}, content())
    ),
    ?assertEqual(
        {error, non_canonical},
        enterprise_announcement_digest:digest({channel, 9223372036854775808}, content())
    ),
    ?assertEqual(
        {error, non_canonical},
        enterprise_announcement_digest:digest({channel, 1}, (content())#{expires_at => 1})
    ),
    ?assertEqual(
        {error, non_canonical},
        enterprise_announcement_digest:digest({channel, 1}, (content())#{important => <<"true">>})
    ).

content() ->
    #{
        title => <<"Fixture announcement">>,
        body => <<"Fixture content">>,
        url => <<"https://oa.example/notice">>,
        important => false
    }.
