-module(day02).
-compile(export_all).

input() ->
  case file:read_file("input/02.txt") of
      {ok, Binary} ->
        string:trim(binary_to_list(Binary));
      {error, Reason} ->
        throw(Reason)
  end.

dist_map_insert(Source, Target, Dist, Map) ->
  maps:update_with(
    {Source, Target},
    fun(Value) -> min(Value, Dist) end,
    Dist,
    Map
  ).

build_dist_map(Waypoints) ->
  build_dist_map(Waypoints ++ Waypoints, #{}).
build_dist_map([], DistMap) -> DistMap;
build_dist_map([Source|Waypoints], PartialDistMap_0) ->
  {_, PartialDistMap_1} = lists:foldl(
    fun(Target, {Dist, Map}) ->
      {Dist+1, dist_map_insert(Source, Target, Dist, Map)}
    end,
    {1, PartialDistMap_0},
    Waypoints
  ),
  build_dist_map(Waypoints, PartialDistMap_1).

part1([], _) -> 0;
part1([_], _) -> 0;
part1([P1,P2|Ps], DistMap) ->
  maps:get({P1, P2}, DistMap) + part1([P2|Ps], DistMap).

char_counts(Str) ->
  lists:foldl(
    fun(Char, Counts) ->
      maps:update_with(Char, fun(V) -> V + 1 end, 1, Counts)
    end,
    #{},
    Str
  ).

decrement_char_count(Char, CharCounts) ->
  case maps:find(Char, CharCounts) of
    {ok, Count} when Count >= 2 ->
      CharCounts#{Char => Count-1};
    _Else ->
      maps:remove(Char, CharCounts)
  end.

longest_path(Source, CharCounts, DistMap) ->
  case maps:keys(CharCounts) of
    [] -> 0;
    [Key|Keys] ->
      {Target, Dist} = lists:foldl(
        fun(Char, {MaxTarget, MaxDist}) ->
          Dist = maps:get({Source, Char}, DistMap),
          case Dist > MaxDist of
            true -> {Char, Dist};
            false -> {MaxTarget, MaxDist}
          end
        end,
        {Key, maps:get({Source, Key}, DistMap)},
        Keys
      ),
      Dist + longest_path(
        Target,
        decrement_char_count(Target, CharCounts),
        DistMap
      )
  end.

part2(Program, DistMap) ->
  longest_path($r, char_counts(Program), DistMap).

main() -> main(input()).
main(Program) ->
  DistMap = build_dist_map("roygbv"),
  io:format("Part 1: ~p~n", [part1("r" ++ Program, DistMap)]),
  io:format("Part 2: ~p~n", [part2(Program, DistMap)]).
