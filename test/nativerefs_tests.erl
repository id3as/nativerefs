-module(nativerefs_tests).

-include_lib("eunit/include/eunit.hrl").

%% Run in a VM of their own, see in_own_vm/2
-export([ own_refs/2
        , shared_ref/2
        , locked_updates/2
        , memory_growth/1
        ]).

%%------------------------------------------------------------------------------
%% One process
%%------------------------------------------------------------------------------
read_returns_the_latest_write_test() ->
  {ok, Ref} = nativerefs:ref_new({first, [1, 2, 3]}),
  ?assertEqual({ok, {first, [1, 2, 3]}}, nativerefs:ref_read(Ref)),
  ok = nativerefs:ref_write(Ref, #{second => <<"value">>}),
  ?assertEqual({ok, #{second => <<"value">>}}, nativerefs:ref_read(Ref)),
  ok = nativerefs:ref_try_write(Ref, third),
  ?assertEqual({ok, third}, nativerefs:ref_read(Ref)).

a_value_read_outlives_the_write_that_replaces_it_test() ->
  Value = {value, lists:seq(1, 100), binary:copy(<<"x">>, 1000)},
  {ok, Ref} = nativerefs:ref_new(Value),
  {ok, Read} = nativerefs:ref_read(Ref),
  ok = nativerefs:ref_write(Ref, replaced),
  erlang:garbage_collect(),
  ?assertEqual({value, lists:seq(1, 100), binary:copy(<<"x">>, 1000)}, Read).

locked_ref_can_be_read_but_not_claimed_test() ->
  {ok, Ref} = nativerefs:ref_new(1),
  {ok, Lock, 1} = nativerefs:ref_read_with_lock(Ref),
  ?assertEqual(busy, nativerefs:ref_try_read_with_lock(Ref)),
  ?assertEqual(busy, nativerefs:ref_try_write(Ref, 2)),
  ?assertEqual({ok, 1}, nativerefs:ref_read(Ref)),
  ok = nativerefs:ref_write_with_lock(Lock, 3),
  ?assertEqual({error, already_used}, nativerefs:ref_write_with_lock(Lock, 4)),
  ?assertEqual({ok, 3}, nativerefs:ref_read(Ref)).

%%------------------------------------------------------------------------------
%% Several processes at once
%%------------------------------------------------------------------------------
several_processes_each_with_their_own_refs_test_() ->
  [ in_own_vm(own_refs, [Processes, 20000]) || Processes <- [2, 4, 10] ].

several_processes_reading_and_writing_one_ref_test_() ->
  in_own_vm(shared_ref, [4, 20000]).

updates_made_with_the_lock_are_all_kept_test_() ->
  in_own_vm(locked_updates, [4, 2000]).

replaced_values_are_freed_test_() ->
  in_own_vm(memory_growth, [300000]).

%% A fault in the NIF takes the whole VM with it, so these run in another one:
%% a crash there is then a failed test, not the end of the run.
in_own_vm(Function, Args) ->
  Title = lists:flatten(io_lib:format("~p ~p", [Function, Args])),
  {timeout, 120, {Title, fun() ->
    Paths = lists:usort([filename:dirname(code:which(M)) || M <- [nativerefs, ?MODULE]]),
    {ok, Peer, _} = peer:start(#{ connection => standard_io
                                , args => lists:append([["-pa", P] || P <- Paths]) }),
    Result = try peer:call(Peer, ?MODULE, Function, Args, 110000)
             catch _:Reason -> {vm_died, Reason}
             end,
    try peer:stop(Peer) catch _:_ -> already_gone end,
    ?assertEqual(ok, Result)
  end}}.

%% Every process makes refs that nobody else has, and reads each one back.
own_refs(Processes, Count) ->
  no_wrong_values(Processes, fun(Id) ->
    count_wrong(Count, fun(N) ->
      Value = value(Id, N),
      {ok, Ref} = nativerefs:ref_new(Value),
      {ok, Read} = nativerefs:ref_read(Ref),
      Read =:= Value
    end)
  end).

%% Every read of a ref that others are writing is a value somebody wrote, whole.
shared_ref(Processes, Count) ->
  {ok, Ref} = nativerefs:ref_new(value(0, 0)),
  no_wrong_values(Processes, fun(Id) ->
    count_wrong(Count, fun(N) ->
      _ = nativerefs:ref_try_write(Ref, value(Id, N)),
      {ok, #{ key := {WId, WN} } = Read} = nativerefs:ref_read(Ref),
      Read =:= value(WId, WN)
    end)
  end).

locked_updates(Processes, Count) ->
  {ok, Ref} = nativerefs:ref_new(0),
  ok = no_wrong_values(Processes, fun(_) ->
    count_wrong(Count, fun(_) ->
      {ok, Lock, Value} = nativerefs:ref_read_with_lock(Ref),
      ok =:= nativerefs:ref_write_with_lock(Lock, Value + 1)
    end)
  end),
  Expected = Processes * Count,
  case nativerefs:ref_read(Ref) of
    {ok, Expected} -> ok;
    {ok, Other} -> {wanted, Expected, got, Other}
  end.

%% The values written come to about 1 GB; keeping them all is the failure.
memory_growth(Writes) ->
  {ok, Ref} = nativerefs:ref_new(none),
  Value = lists:seq(1, 100),
  Before = resident_mb(),
  [ ok = nativerefs:ref_try_write(Ref, {N, Value}) || N <- lists:seq(1, Writes) ],
  case resident_mb() - Before of
    Grown when Grown < 200 -> ok;
    Grown -> {grew_by_mb, Grown}
  end.

%%------------------------------------------------------------------------------
value(Id, N) ->
  #{ key => {Id, N}, list => [Id, N, {Id, N}], nested => {just, {N, Id}} }.

count_wrong(Count, Check) ->
  length([ N || N <- lists:seq(1, Count), not Check(N) ]).

no_wrong_values(Processes, Work) ->
  Workers = [ spawn_monitor(fun() -> exit({wrong, Work(Id)}) end) || Id <- lists:seq(1, Processes) ],
  Results = [ receive {'DOWN', Monitor, process, Pid, Result} -> Result end || {Pid, Monitor} <- Workers ],
  case [ R || R <- Results, R =/= {wrong, 0} ] of
    [] -> ok;
    Bad -> Bad
  end.

resident_mb() ->
  list_to_integer(string:trim(os:cmd("ps -o rss= -p " ++ os:getpid()))) div 1024.
