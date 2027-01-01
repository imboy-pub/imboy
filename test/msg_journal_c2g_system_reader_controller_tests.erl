-module(msg_journal_c2g_system_reader_controller_tests).
-include_lib("eunit/include/eunit.hrl").
-define(M,msg_journal_c2g_system_reader_controller).
-define(OLD,<<"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa">>).
-define(NEW,<<"bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb">>).
-define(OTHER,<<"cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc">>).
-define(D,<<1:256>>).
-define(DRAIN,<<2:256>>).
fresh_exact_inventory_test()->
    C=#{fingerprint=>?NEW,digest=>?D,admission=>legacy},
    I=#{floor=>legacy,backend_fingerprints=>[?NEW],observed_backend=>[?NEW]},
    {ok,1,[?NEW],[],R}=?M:plan(fresh,I,C,legacy,?DRAIN),
    ?assertEqual(32,byte_size(R)),
    ?assertMatch({error,_},?M:plan(fresh,I#{observed_backend=>[]},C,legacy,?DRAIN)),
    ?assertMatch({error,_},?M:plan(fresh,I#{backend_fingerprints=>[?NEW,?OTHER]},C,legacy,?DRAIN)),
    ?assertMatch({error,_},?M:plan(fresh,I,C#{digest=><<>>},legacy,?DRAIN)),
    ?assertMatch({error,_},?M:plan(fresh,I,C,legacy,<<>>)).
upgrade_requires_old_distinct_and_exact_inventory_test()->
    C=#{fingerprint=>?NEW,digest=>?D,admission=>{inactive,4}},
    F=#{schema=>4,epoch=>4,cohort=>[?OLD],retired=>[]},
    I=#{floor=>F,backend_fingerprints=>[?OLD,?NEW],observed_backend=>[?OLD,?NEW]},
    {ok,5,[?NEW],[?OLD],R}=?M:plan(upgrade,I,C,{?OLD,?D},?DRAIN),
    ?assertMatch({error,_},?M:plan(upgrade,I,C,{?NEW,?D},?DRAIN)),
    ?assertMatch({error,_},?M:plan(upgrade,I#{floor=>F#{retired=>[?NEW]}},C,{?OLD,?D},?DRAIN)),
    ?assertMatch({error,_},?M:plan(upgrade,I#{floor=>F#{cohort=>[?OLD,?OTHER]}},C,{?OLD,?D},?DRAIN)),
    ?assertMatch({error,_},?M:plan(upgrade,I#{observed_backend=>[?NEW]},C,{?OLD,?D},?DRAIN)),
    ?assertMatch({error,_},?M:plan(upgrade,I,C#{admission=>{active,4}},{?OLD,?D},?DRAIN)),
    ?assertNotEqual(R,element(5,?M:plan(upgrade,I,C,{?OLD,?D},<<3:256>>))).
resume_only_original_binding_test()->
    C0=#{fingerprint=>?NEW,digest=>?D,admission=>{inactive,4}},
    I0=#{floor=>#{schema=>4,epoch=>4,cohort=>[?OLD],retired=>[]},
        backend_fingerprints=>[?OLD,?NEW],observed_backend=>[?OLD,?NEW]},
    {ok,5,[?NEW],[?OLD],R}=?M:plan(upgrade,I0,C0,{?OLD,?D},?DRAIN),
    C=C0#{admission=>{active,5}},
    F=#{schema=>5,epoch=>5,cohort=>[?NEW],retired=>[?OLD],receipt=>R},
    I=#{floor=>F,backend_fingerprints=>[?NEW],observed_backend=>[?NEW]},
    ?assertEqual({ok,5,[?NEW],[],R},?M:resume(I,C,{?OLD,?D},?DRAIN)),
    ?assertMatch({error,_},?M:resume(I,C,{?OLD,?D},?D)),
    ?assertMatch({error,_},?M:resume(I,C#{digest=><<3:256>>},{?OLD,?D},?DRAIN)),
    ?assertMatch({error,_},?M:resume(I#{backend_fingerprints=>[?NEW,?OTHER]},C,{?OLD,?D},?DRAIN)),
    ?assertMatch({error,_},?M:resume(I,C#{admission=>{active,4}},{?OLD,?D},?DRAIN)),
    ?assertMatch({error,_},?M:plan(upgrade,I,C,{?OLD,?D},?DRAIN)).
embedded_explicit_floor_without_downgrade_test()->
    C=#{fingerprint=>?NEW,digest=>?D},
    ?assertMatch({ok,1,[],_},?M:embedded_plan(fresh,legacy,C,?DRAIN,<<>>)),
    F=#{schema=>4,epoch=>4,cohort=>[?OLD]},
    {ok,5,[?OLD],R}=?M:embedded_plan(upgrade,F,C,?DRAIN,<<>>),
    ?assertMatch({error,_},?M:embedded_plan(upgrade,F#{cohort=>[?OLD,?OTHER]},C,?DRAIN,<<>>)),
    V5=#{schema=>5,epoch=>5,cohort=>[?NEW],receipt=>R,retired=>[?OLD]},
    ?assertEqual({ok,5,[],R},?M:embedded_plan(resume,V5,C,?DRAIN,?OLD)),
    ?assertMatch({error,_},?M:embedded_plan(resume,V5,C,?D,?OLD)),
    ?assertMatch({error,_},?M:embedded_plan(resume,V5,C#{digest=><<3:256>>},?DRAIN,?OLD)),
    ?assertMatch({error,_},?M:embedded_plan(upgrade,V5,C,?DRAIN,<<>>)).

%% Compile and execute the actual standalone CLI local floor classifier.
%% This is the same function called by snapshot_old_reader and rollback
%% via c2g-reader-probe, not a second implementation of its policy.
legacy_cli_local_v4_v5_floor_guard_test()->
    {ok,Source}=file:read_file("scripts/imboy_ctl"),
    [_,Body]=binary:split(Source,<<"\n">>),
    {ok,Tokens,_}=erl_scan:string(unicode:characters_to_list(Body)),
    FormTokens=find_local_floor_form(Tokens),
    {ok,Form}=erl_parse:parse_form(FormTokens),
    Mod=imboy_ctl_local_floor_test_fixture,
    {ok,Mod,Beam}=compile:forms([{attribute,1,module,Mod},{attribute,1,export,[{local_reader_floor_mode,1}]},Form],[binary]),
    {module,Mod}=code:load_binary(Mod,"scripts/imboy_ctl",Beam),
    try
        Class=fun Mod:local_reader_floor_mode/1,
        F=#{schema=>4,epoch=>1,cohort=>[?OLD],retired=>[],receipt=>?D},
        ?assertEqual(local,Class(legacy_api_absent)),
        ?assertEqual(local,Class({ok,legacy,leader})),
        ?assertEqual(local,Class({ok,F,leader})),
        ?assertEqual(schema5,Class({ok,F#{schema=>5},leader})),
        ?assertEqual(unknown,Class({ok,unknown,leader})),
        ?assertEqual(unknown,Class({error,unavailable})),
        ?assertEqual(unknown,Class({badrpc,{'EXIT',{undef,[]}}})),
        ?assertEqual(unknown,Class({ok,F#{cohort=>[]},leader})),
        ?assertEqual(unknown,Class({ok,F#{retired=>[?OLD]},leader}))
    after code:delete(Mod),code:purge(Mod) end.
find_local_floor_form([{atom,_,local_reader_floor_mode}|_]=Tokens)->
    {Form,[{dot,_}=Dot|_]}=lists:splitwith(fun(T)->element(1,T)=/=dot end,Tokens),
    case erl_parse:parse_form(Form++[Dot]) of
        {ok,{function,_,local_reader_floor_mode,1,_}}->Form++[Dot];
        _->find_local_floor_form(tl(Tokens))
    end;
find_local_floor_form([_|Rest])->find_local_floor_form(Rest).
