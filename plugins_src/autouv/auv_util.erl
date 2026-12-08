%%
%%  auv_util.erl --
%%
%%     Some utilities used by the other AutoUV modules.
%%
%%  Copyright (c) 2002-2011 Dan Gudmundsson, Bjorn Gustavsson
%%
%%  See the file "license.terms" for information on usage and redistribution
%%  of this file, and for a DISCLAIMER OF ALL WARRANTIES.
%%
%%     $Id$
%%

-module(auv_util).

-export([maxmin/1]).
-export([moveAndScale/5]).
-export([outer_edges/2,outer_edges/3]).
-export([number/1,number/2]).
-export([mark_segments/4,make_mat/1,seg_materials/0, uv_mode/1]).

%% Packing of the charts, see auv_placement.
-export([validate_options/1, rotation_angles/2, rotated_bounds/3,
         unique_orientations/1,
         chart_obb/1, chart_bbox/1, is_movable/2, critical_unpacked/4,
         rotate_chart/3, transform_chart/3, place_chart/3,
         extract_polygons/1, fit_scale/4]).

-include_lib("wings/src/wings.hrl").
-include("auv.hrl").

-import(lists, [foldl/3,reverse/1,sort/1]).

-define(SCALE_MIN, 0.25).
-define(SCALE_MAX, 4.0).
-define(SCALE_TRIES, 6).

moveAndScale([{Id, {X0, Y0,_}}|R], XD, YD, Scale, Acc) ->
    moveAndScale(R, XD,YD, Scale, 
		 [{Id, {X0*Scale+XD,Y0*Scale+YD,0.0}}|Acc]);
moveAndScale([],_,_,_,Acc) ->
    reverse(Acc).

maxmin([{Id, {X,Y,_}}|Rest]) ->
    maxmin(Rest, {Id, X},{Id, X},{Id, Y},{Id, Y});
maxmin([{Id, {X,Y}}|Rest]) ->
    maxmin(Rest, {Id, X},{Id, X},{Id, Y},{Id, Y}).

maxmin([],Xmin,Xmax,Ymin,Ymax) ->
    {Xmin,Xmax,Ymin,Ymax};
maxmin([{Id, {X,Y,_}}|Rest], 
       XMin={_IdX0,X0}, XMax={_IdX1,X1}, 
       YMin={_IdY0,Y0}, YMax={_IdY1,Y1}) ->
    if 	X > X1 ->
	    if Y > Y1 -> maxmin(Rest, XMin, {Id,X}, YMin, {Id,Y});
	       Y < Y0 -> maxmin(Rest, XMin, {Id,X}, {Id,Y}, YMax);
	       true ->   maxmin(Rest, XMin, {Id,X}, YMin, YMax)
	    end;
	X < X0 ->
	    if Y > Y1 -> maxmin(Rest,{Id,X}, XMax, YMin, {Id,Y});
	       Y < Y0 -> maxmin(Rest,{Id,X}, XMax, {Id,Y}, YMax);
	       true ->   maxmin(Rest,{Id,X}, XMax, YMin, YMax)
	    end;
	Y > Y1 ->
	    maxmin(Rest,XMin, XMax, YMin, {Id,Y});
	Y < Y0 ->
	    maxmin(Rest,XMin, XMax, {Id,Y}, YMax);
	true ->
	    maxmin(Rest,XMin, XMax, YMin, YMax)
    end;
maxmin([{Id, {X,Y}}|Rest], 
       XMin={_IdX0,X0}, XMax={_IdX1,X1}, 
       YMin={_IdY0,Y0}, YMax={_IdY1,Y1}) ->
    if 	X > X1 ->
	    if Y > Y1 -> maxmin(Rest, XMin, {Id,X}, YMin, {Id,Y});
	       Y < Y0 -> maxmin(Rest, XMin, {Id,X}, {Id,Y}, YMax);
	       true ->   maxmin(Rest, XMin, {Id,X}, YMin, YMax)
	    end;
	X < X0 ->
	    if Y > Y1 -> maxmin(Rest,{Id,X}, XMax, YMin, {Id,Y});
	       Y < Y0 -> maxmin(Rest,{Id,X}, XMax, {Id,Y}, YMax);
	       true ->   maxmin(Rest,{Id,X}, XMax, YMin, YMax)
	    end;
	Y > Y1 ->
	    maxmin(Rest,XMin, XMax, YMin, {Id,Y});
	Y < Y0 ->
	    maxmin(Rest,XMin, XMax, {Id,Y}, YMax);
	true ->
	    maxmin(Rest,XMin, XMax, YMin, YMax)
    end.

outer_edges(Faces0, We) ->
    outer_edges(Faces0, We, true).
outer_edges(Faces0, We, VisibleOnly) ->    
    %% I use normals here to detect direction of face and remove 
    %% faces with wrong direction.
    Faces1 = case VisibleOnly of 
		 true ->
		     foldl(fun(Face, Acc)-> 
				   Zval = e3d_vec:dot(wings_face:normal(Face, We), 
						      {0.0,0.0,1.0}),
				   case Zval >= 0.0 of
				       true -> [Face|Acc];
				       _ -> Acc
				   end
			   end, [], Faces0);
		 false ->
		     Faces0
	     end,
    S = wings_face:fold_faces(fun(Face, _, E, _, A) -> [{E,Face}|A] end, [], Faces1, We),
    outer_edges_1(sort(S), []).
outer_edges_1([{E,_},{E,_}|T], Out) ->
    outer_edges_1(T, Out);
outer_edges_1([E|T], Out) ->
    outer_edges_1(T, [E|Out]);
outer_edges_1([], Out) -> reverse(Out).

number(L) ->
    ?MODULE:number(L,0).
number([H|T], N) ->
    [{N,H}|number(T, N+1)];
number([], _) -> [].


mark_segments(Charts0, Cuts, We0, St) ->
    We = We0#we{he=Cuts},			%Hard edges mark the cuts.

    %% Use materials to mark different charts.
    Template = list_to_tuple([auv_util:make_mat(Diff) ||
				 {_,Diff} <- seg_materials()]),
    Charts = reuse_materials(Charts0, We0, length(Charts0)),
    assign_materials(Charts, We, Template, 0, St).

assign_materials([Faces|T], We0, Template, I0, #st{mat=Mat0}=St0) ->
    I = I0 + 1,
    MatName = list_to_atom("AuvChart" ++ integer_to_list(I)),
    We = wings_facemat:assign(MatName, Faces, We0),
    case gb_trees:is_defined(MatName, Mat0) of
	true ->
	    assign_materials(T, We, Template, I, St0);
	false ->
	    MatDef = element(I0 rem tuple_size(Template) + 1, Template),
	    {St,[]} = wings_material:add_materials([{MatName,MatDef}], St0),
	    assign_materials(T, We, Template, I, St)
    end;
assign_materials([], #we{id=Id}=We, _, _, #st{shapes=Shs0}=St) ->
    Shs = gb_trees:update(Id, We, Shs0),
    St#st{shapes=Shs}.

make_mat(Diff) ->
    [{opengl,[{diffuse,Diff}, {metallic, 0.0}, {roughness, 1.0}]}].

seg_materials() -> % Intensity 0.7 for all
    [{'AuvChart1',{0.7,0.7,0.0}},  % Yellow
     {'AuvChart2',{0.0,0.7,0.7}},  % Cyan
     {'AuvChart3',{0.7,0.0,0.7}},  % Magenta
     separator,
     {'AuvChart4',{0.4,0.7,0.0}},  % Yellow -> Green
     {'AuvChart5',{0.0,0.4,0.7}},  % Cyan -> Blue
     {'AuvChart6',{0.7,0.0,0.4}},  % Magenta -> Red
     separator,
     {'AuvChart7',{0.0,0.7,0.4}},  % Cyan -> Green
     {'AuvChart8',{0.4,0.0,0.7}},  % Magenta -> Blue
     {'AuvChart9',{0.7,0.4,0.0}}]. 

reuse_materials(Charts, _We, Size)
  when Size < 10 ->
    Charts;
reuse_materials(Charts0, We, Size) ->
    MakeSet = fun(Chart) ->
		      Set0 = gb_sets:from_ordset(lists:sort(Chart)),
		      Set = wings_face:extend_border(Set0, We),
		      {gb_sets:size(Set), Set, Chart}
	      end,
    Charts1 = lists:sort([MakeSet(Chart) || Chart <- Charts0]),
    reuse_materials(lists:reverse(Charts1), We, Size, []).

reuse_materials([Chart|Rest], We, Size0, Done)
  when Size0 > 9 ->
    {Next, Combined, Size} =
	reuse_materials_1(Chart, Rest, Size0, We, []),
    reuse_materials(Next, We, Size, [Combined|Done]);
reuse_materials(Rest, _, _, Done) ->
    Done ++ [Fs || {_, _, Fs} <- Rest].

reuse_materials_1(Orig={_, Outer, Fs0}, [Keep = {_, Chart,Fs1}|Rest],
		    Size, We, Acc) ->
    case gb_sets:is_disjoint(Outer, Chart) of
	true ->
	    Border = gb_sets:union(Outer, Chart),
	    reuse_materials_1({0,Border,Fs0++Fs1}, Rest, Size-1, We, Acc);
	false ->
	    reuse_materials_1(Orig, Rest, Size, We, [Keep|Acc])
    end;
reuse_materials_1({_, _, Combined}, [], Size, _We, Acc) ->
    {lists:reverse(Acc), Combined, Size}.

uv_mode({camera,Mode}) -> Mode;
uv_mode(_) -> arrange.

%%%
%%% Options
%%%

%% -> {Gap, Margin, RotationStep, Profile, Normalize, Origin} | {error, invalid_options}
%% Gap and Margin come back as fractions of the tile side (input is percent).
validate_options(Options) ->
    Gap = maps:get(gap, Options, 0),
    Margin = maps:get(margin, Options, 0),
    RotationStep = maps:get(rotation_step, Options, 0),
    Profile = maps:get(profile, Options, balanced),
    Normalize = maps:get(normalize, Options, false),
    Origin = maps:get(origin, Options, {+0.0, +0.0}),
    ValidateAll = valid_percent(Gap) andalso valid_percent(Margin) andalso
        valid_rotation_step(RotationStep) andalso valid_profile(Profile) andalso
        is_boolean(Normalize) andalso valid_origin(Origin),
    case ValidateAll of
        true ->
            {Gap/100.0, Margin/100.0, RotationStep, Profile, Normalize,
             Origin};
        false ->
            {error, invalid_options}
    end.

valid_rotation_step(0) -> true;
valid_rotation_step(7) -> true;
valid_rotation_step(15) -> true;
valid_rotation_step(30) -> true;
valid_rotation_step(45) -> true;
valid_rotation_step(90) -> true;
valid_rotation_step(_) -> false.

valid_profile(fast) -> true;
valid_profile(balanced) -> true;
valid_profile(quality) -> true;
valid_profile(max) -> true;
valid_profile(_) -> false.

valid_percent(Value) when is_number(Value), Value >= 0 ->
    true;
valid_percent(_) ->
    false.

valid_origin({U, V}) ->
    is_number(U) andalso is_number(V);
valid_origin(_) ->
    false.

%%%
%%% Rotation candidates
%%%

%% Angles in [0,180) every Step degrees, reduced to at most MaxSearch evenly
%% spaced values.
rotation_angles(0, _MaxSearch) ->
    [0.0];
rotation_angles(Step, MaxSearch) ->
    All = [float(A) || A <- lists:seq(0, 179, Step)],
    Count = length(All),
    case Count =< MaxSearch of
        true ->
            All;
        false when MaxSearch =< 1 ->
            [hd(All)];
        false ->
            Indices =
                lists:usort(
                  [1 + round((I * (Count - 1)) / (MaxSearch - 1))
                   || I <- lists:seq(0, MaxSearch - 1)]),
            [lists:nth(I, All) || I <- Indices]
    end.

%% Bounding box of a W x H rectangle rotated Angle degrees.
rotated_bounds(W, H, +0.0) ->
    {W, H};
rotated_bounds(W, H, Angle) ->
    Rad = (Angle * math:pi()) / 180.0,
    C = abs(math:cos(Rad)),
    S = abs(math:sin(Rad)),
    {(C * W) + (S * H), (S * W) + (C * H)}.

%% One candidate {Angle, ...} per angle; the first one wins.
unique_orientations(Candidates) ->
    lists:ukeysort(1, Candidates).

%% -> none | {Rotation, W, H}: rotation (degrees) that aligns the chart's
%% minimum-area OBB with the axes, and the OBB size.
chart_obb(#we{vp=Vs}) ->
    Points = [{X, Y} || {X, Y, _} <- array:sparse_to_list(Vs)],
    Count = length(lists:usort(Points)),
    case Count < 3 of
        true ->
            none;
        false ->
            Hull = e3d_bv:convex_hull_2d(Points),
            {Angle, _Area} = e3d_bv:min_area_obb_2d(Hull),
            {{MinX, MinY}, {MaxX, MaxY}} =
                e3d_bv:obb_bounds_2d(Hull, (Angle * math:pi()) / 180.0),
            W = MaxX - MinX,
            H = MaxY - MinY,
            case (W < ?EPS) orelse (H < ?EPS) of
                true -> none;
                false -> {-Angle, W, H}
            end
    end.

%%%
%%% Chart bounds
%%%

%% chart_box(We) -> {{X0,Y0,Z0},{X1,Y1,Z1}}
%%  The bounding box of the vertices of a chart.
chart_box(#we{vp=Vs}) ->
    e3d_bv:box(array:sparse_to_list(Vs)).

%% {X0, Y0, W, H} of the chart, or 'degenerate' (no vertices or no extent).
chart_bbox(#we{vp=Vs}) ->
    case array:sparse_to_list(Vs) of
        [] ->
            degenerate;
        Positions ->
            {{X0,Y0,_}, {X1,Y1,_}} = e3d_bv:box(Positions),
            W = X1 - X0,
            H = Y1 - Y0,
            case (W < ?EPS) orelse (H < ?EPS) of
                true -> degenerate;
                false -> {X0, Y0, W, H}
            end
    end.

chart_bounds(#we{}=We) ->
    {{X0,Y0,_}, {X1,Y1,_}} = chart_box(We),
    {X0,Y0,X1-X0,Y1-Y0}.

bounds_overlap({X1,Y1,W1,H1}, {X2,Y2,W2,H2}) ->
    (X1 < (X2 + W2)) andalso ((X1 + W1) > X2) andalso
    (Y1 < (Y2 + H2)) andalso ((Y1 + H1) > Y2).

is_movable(_Id, all) ->
    true;
is_movable(Id, Ids) when is_list(Ids) ->
    lists:member(Id, Ids).

%% Unpacked charts whose bbox still overlaps an obstacle (fixed or placed).
critical_unpacked(_Charts, _Placed, [], _FixedIds) ->
    [];
critical_unpacked(Charts, Placed, Unpacked, FixedIds) ->
    FixedSet = gb_sets:from_list(FixedIds),
    Candidates = [Id || Id <- Unpacked,
                        not gb_sets:is_member(Id, FixedSet)],
    FixedBounds = [chart_bounds(We)
                   || We <- Charts,
                      gb_sets:is_member(We#we.id, FixedSet)],
    PlacedBounds = [Bounds || {_Id, We} <- Placed,
                              Bounds <- [chart_bounds(We)]],
    ObstacleBounds = FixedBounds ++ PlacedBounds,
    [Id || Id <- Candidates, hits_obstacle(Id, Charts, ObstacleBounds)].

hits_obstacle(Id, Charts, ObstacleBounds) ->
    case lists:keyfind(Id, #we.id, Charts) of
        false ->
            false;
        We ->
            Bounds = chart_bounds(We),
            lists:any(fun(Other) ->
                              bounds_overlap(Bounds, Other)
                      end, ObstacleBounds)
    end.

%%%
%%% Chart transforms
%%%

%% rotate_chart(Angle, Center, We) -> We
%%  Rotates the chart Angle degrees (counterclockwise) around Center.
rotate_chart(Angle, Center, We) ->
    Rot0 = e3d_mat:translate(e3d_vec:neg(Center)),
    Rot1 = e3d_mat:mul(e3d_mat:rotate(float(Angle), {0.0,0.0,1.0}), Rot0),
    Rot = e3d_mat:mul(e3d_mat:translate(Center), Rot1),
    wings_we:transform_vs(Rot, We).

%% Rotates Angle degrees (counterclockwise) around the bbox center.
rotate_chart_bbox(We, Angle) ->
    case abs(Angle) < ?EPS of
        true ->
            We;
        false ->
            {{X0,Y0,_},{X1,Y1,_}} = chart_box(We),
            C = {(X0 + X1) / 2.0, (Y0 + Y1) / 2.0, +0.0},
            rotate_chart(float(Angle), C, We)
    end.

%% Rotates around the bbox center, then translates by {Dx,Dy}.
transform_chart(We, Angle, {Dx, Dy}) ->
    We1 = rotate_chart_bbox(We, Angle),
    wings_we:transform_vs(e3d_mat:translate({Dx, Dy, +0.0}), We1).

%% Rotates, then moves the center of the rotated bbox to the center of {X,Y,W,H}.
place_chart(We, {X, Y, W, H}, Angle) ->
    We1 = rotate_chart_bbox(We, Angle),
    {{X0,Y0,_},{X1,Y1,_}} = chart_box(We1),
    Dx = (X + (W / 2.0)) - ((X0 + X1) / 2.0),
    Dy = (Y + (H / 2.0)) - ((Y0 + Y1) / 2.0),
    wings_we:transform_vs(e3d_mat:translate({Dx, Dy, +0.0}), We1).

%%%
%%% Scale to fit
%%%

%% fit_scale(PackFun, Charts, Movable, Options) -> PackFun's result
%% With option scale => true and every chart movable, searches the largest
%% uniform scale (SCALE_MIN..SCALE_MAX) at which all charts still fit, calling
%% PackFun(Charts) with scaled copies of the charts. The result is the one of
%% the best scale, with 'scale' added; when nothing fits it is the unscaled one.
fit_scale(PackFun, Charts, Movable, Options) ->
    Enabled = maps:get(scale, Options, false) andalso all_movable(Charts, Movable),
    Valid = case Enabled of
                true -> validate_options(Options);
                false -> none
            end,
    case Valid of
        {_Gap, Margin, _Step, _Profile, _Normalize, {_U, V}} ->
            scale_search(PackFun, Charts, 1.0 - (2.0 * Margin), V + Margin);
        _ ->
            PackFun(Charts)
    end.

all_movable(_Charts, all) ->
    true;
all_movable(Charts, Ids) ->
    lists:all(fun(#we{id=Id}) -> lists:member(Id, Ids) end, Charts).

scale_search(PackFun, Charts, Side, Y0) ->
    Run = fun(S) -> scaled_run(PackFun, Charts, S, Y0) end,
    case Run(1.0) of
        {error, _}=Error ->
            Error;
        {_, Fits, _, _, _}=Base ->
            {Lo, Hi} = case Fits of
                           true -> {Base, none};
                           false -> {none, Base}
                       end,
            scale_loop(Run, Side, Base, Lo, Hi, ?SCALE_TRIES)
    end.

%% -> {Scale, Fits, Result, UsedHeight, PackedFraction} | {error, Reason}
scaled_run(PackFun, Charts, S, Y0) ->
    Cs = case S =:= 1.0 of
             true -> Charts;
             false -> [scale_chart(We, S) || We <- Charts]
         end,
    case PackFun(Cs) of
        {error, _}=Error ->
            Error;
        #{placed := Placed, unpacked := Unpacked, degenerate := Degenerate,
          stats := Stats}=R ->
            Tops = [Y + H || {_, We} <- Placed, {_, Y, _, H} <- [chart_bbox(We)]],
            Top = lists:max([Y0 | Tops]),
            Total = maps:get(movable_area, Stats),
            Packed = maps:get(packed_area, Stats),
            Frac = case Total > ?EPS of
                       true -> Packed / Total;
                       false -> 1.0
                   end,
            Fits = (Unpacked -- Degenerate) =:= [],
            {S, Fits, R#{scale => S}, Top - Y0, Frac}
    end.

scale_loop(_Run, _Side, Base, Lo, _Hi, 0) ->
    scale_result(Lo, Base);
scale_loop(Run, Side, Base, Lo, Hi, Tries) ->
    case next_scale(Lo, Hi, Side) of
        stop ->
            scale_result(Lo, Base);
        S ->
            case Run(S) of
                {error, _}=Error ->
                    Error;
                {_, true, _, _, _}=Res ->
                    scale_loop(Run, Side, Base, Res, Hi, Tries - 1);
                {_, false, _, _, _}=Res ->
                    scale_loop(Run, Side, Base, Lo, Res, Tries - 1)
            end
    end.

next_scale(none, {Sh, _, _, _, Frac}, _Side) ->
    case Sh =< (?SCALE_MIN + ?EPS) of
        true ->
            stop;
        false ->
            C = max(?SCALE_MIN, Sh * math:sqrt(Frac) * 0.95),
            case C >= (Sh * 0.99) of
                true -> max(?SCALE_MIN, Sh * 0.9);
                false -> C
            end
    end;
next_scale({Sl, _, _, Used, _}, none, Side) ->
    case Used > ?EPS of
        false ->
            stop;
        true ->
            C = min(?SCALE_MAX, Sl * math:sqrt(Side / Used) * 0.99),
            case C < (Sl * 1.01) of
                true -> stop;
                false -> C
            end
    end;
next_scale({Sl, _, _, _, _}, {Sh, _, _, _, _}, _Side) ->
    case (Sh / Sl) < 1.02 of
        true -> stop;
        false -> math:sqrt(Sl * Sh)
    end.

scale_result(none, {_, _, R, _, _}) -> R;
scale_result({_, _, R, _, _}, _Base) -> R.

%% Uniform scale around the bbox center.
scale_chart(We, S) ->
    {{X0,Y0,_},{X1,Y1,_}} = chart_box(We),
    C = {(X0 + X1) / 2.0, (Y0 + Y1) / 2.0, +0.0},
    M = e3d_mat:mul(e3d_mat:translate(C),
                    e3d_mat:mul(e3d_mat:scale(S, S, 1.0),
                                e3d_mat:translate(e3d_vec:neg(C)))),
    wings_we:transform_vs(M, We).

%%%
%%% Outline extraction
%%%

%% -> [{Id, none | {{Perim, Vs}, [{Perim, Vs}]}}]
%% The loop with the largest area is the outline, the others are holes;
%% 'none' for charts without hole faces.
extract_polygons(WeList) ->
    [extract_chart(We) || We <- WeList].

extract_chart(#we{id=Id, fs=Ftab, vp=Vtab}=We) ->
    HoleFs = [F || F <- gb_trees:keys(Ftab), F < 0],
    Loops = case HoleFs of
                [] ->
                    [];
                _ ->
                    Edges = wings_face:outer_edges(HoleFs, We),
                    wings_edge_loop:edge_loop_vertices(Edges, We)
            end,
    Items = [{loop_area(L, Vtab), loop_length(L, Vtab), L}
             || L <- Loops, length(L) >= 3],
    Sorted = lists:reverse(lists:keysort(1, Items)),
    case Sorted of
        [] ->
            {Id, none};
        [{_, Len, Outer} | Inner] ->
            {Id, {{Len, Outer}, [{PL, L} || {_, PL, L} <- Inner]}}
    end.

%% Closed pairs of consecutive vertices.
loop_pairs(L) -> lists:zip(L, tl(L) ++ [hd(L)]).

loop_length(L, Vtab) ->
    lists:sum([e3d_vec:dist(array:get(A, Vtab), array:get(B, Vtab))
               || {A, B} <- loop_pairs(L)]).

loop_area(L, Vtab) ->
    S = lists:sum([cross_vs(A, B, Vtab) || {A, B} <- loop_pairs(L)]),
    abs(S) / 2.0.

cross_vs(A, B, Vtab) ->
    {X1, Y1, _} = array:get(A, Vtab),
    {X2, Y2, _} = array:get(B, Vtab),
    (X1 * Y2) - (X2 * Y1).
