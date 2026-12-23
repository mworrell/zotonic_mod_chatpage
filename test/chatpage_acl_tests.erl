-module(chatpage_acl_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

channel_access_test() ->
    User = #context{user_id=42},
    Modules = [z_acl, m_rsc, z_db],
    meck:new(Modules, [passthrough, no_link]),
    try
        meck:expect(m_rsc, rid, fun(<<"10">>, _) -> 10; (Id, _) -> Id end),
        meck:expect(z_acl, rsc_visible, fun(Id, _) -> Id =:= 10 end),
        meck:expect(z_acl, rsc_editable, fun(_, _) -> false end),
        meck:expect(z_acl, is_allowed, fun(use, Mod, _) -> Mod =:= mod_chatpage end),
        ?assertEqual({error, enoent}, m_chatpage:m_get([<<"archive">>, undefined, <<"default">>], #{}, User)),
        ?assertNot(mod_chatpage:can_access(undefined, <<"default">>, User)),
        ?assert(subscribe(<<"default">>, User)),
        ?assertNot(subscribe(<<"editors">>, User)),
        assert_denied(11, <<"default">>, User),
        assert_denied(10, <<"editors">>, User),
        assert_denied(10, <<"mod_admin">>, User),
        assert_denied(10, <<"unknown">>, User),
        meck:expect(z_db, qmap, fun
            (_, [10, <<"default">>, _Limit], _) -> {ok, []};
            (_, [10, <<"default">>, <<"20">>, _Limit], _) -> {ok, []};
            (_, [10, <<"default">>], _) -> {ok, []}
        end),
        Archive = [<<"archive">>, 10, <<"default">>],
        ?assertMatch({ok, {#{<<"messages">> := []}, []}}, m_chatpage:m_get(Archive, #{}, User)),
        ?assertMatch({ok, {#{<<"messages">> := []}, []}}, m_chatpage:m_get(Archive ++ [<<"20">>], #{}, User)),
        ?assertEqual({ok, {[], []}}, m_chatpage:m_get([<<"list">>, 10, <<"default">>], #{}, User)),
        ?assertEqual({ok, {[], []}}, m_chatpage:m_get([<<"recent">>, 10, <<"default">>], #{}, User)),
        meck:expect(z_acl, rsc_editable, fun(_, _) -> true end),
        ?assert(mod_chatpage:can_access(10, <<"editors">>, User)),
        meck:expect(z_acl, is_allowed, fun(use, _, _) -> true end),
        ?assert(mod_chatpage:can_access(10, <<"mod_admin">>, User)),
        meck:expect(z_acl, is_allowed, fun(use, _, _) -> false end),
        assert_denied(10, <<"default">>, User)
    after
        meck:unload(Modules)
    end.

assert_denied(Id, Sub, Context) ->
    lists:foreach(fun(Path) ->
        ?assertEqual({error, eacces}, m_chatpage:m_get(Path, #{}, Context))
    end, [[<<"archive">>, Id, Sub], [<<"archive">>, Id, Sub, <<"20">>],
          [<<"recent">>, Id, Sub], [<<"list">>, Id, Sub]]),
    Msg = #{payload => #{<<"message">> => <<"test">>, <<"uniqueid">> => <<"1">>}},
    ?assertEqual({error, eacces}, m_chatpage:m_post([<<"message">>, Id, Sub], Msg, Context)).

subscribe(Sub, Context) ->
    Topic = [<<"chatpage">>, <<"10">>, Sub],
    Object = #acl_mqtt{topic=Topic, is_wildcard=false, packet=#{}},
    mod_chatpage:observe_acl_is_allowed(#acl_is_allowed{action=subscribe, object=Object}, Context).
