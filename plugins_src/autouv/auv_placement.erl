%%%-------------------------------------------------------------------
%%% File    : auv_placement.erl
%%% Author  : Dan Gudmundsson <dgud@erix.ericsson.se>
%%% Description : Algotrihms for placing charts on texture.
%%%
%%% Created :  7 Oct 2002 by Dan Gudmundsson <dgud@erix.ericsson.se>
%%%-------------------------------------------------------------------
%%  Copyright (c) 2001-2011 Dan Gudmundsson
%%
%%  See the file "license.terms" for information on usage and redistribution
%%  of this file, and for a DISCLAIMER OF ALL WARRANTIES.
%%     $Id$
%%
%%  The packing methods Bounding Box and Polygon, at the end of the file:
%%  Copyright (c) 2026 Micheus Vieira (micheus)

-module(auv_placement).

-include_lib("wings/src/wings.hrl").
-include("auv.hrl").

-export([place_areas/1,place_areas/2,rotate_area/2,group_edge_loops/2]).
%% The packing methods of the Pack command.
-export([pack_maxrects/3,pack_polygon/3]).

-import(lists, [max/1,sort/1,map/2,reverse/1]).

-define(HUGE, 1.0E307).
-define(TINY, 1.0E-300).

%% Bounding Box packing
-record(rect, {x, y, w, h, obb = none}).

%% Polygon packing
-define(CEPS, 1.0e-9).       %% tolerance, in cell units
-define(MAX_SLIDE, 3.0).     %% max slide per move, in cells
-define(MAX_VERIFY, 32).     %% exact-test failures tolerated per rotation
-define(BINS, 32).
-define(BOXPAD, 1.0e-6).
-define(PROBE, 1.0e-7).

%% Returns a gb_tree with areas...
place_areas(Areas) ->
    place_areas(arrange, Areas).

%% The 'preserve' mode will keep the projection layout for the UV islands
place_areas(preserve, Areas0) ->
    Measure = fun(We, [{Xmin0,Xmax0},{Ymin0,Ymax0}]) ->
            [{Xmin,Xmax},{Ymin,Ymax}] = bbox(We),
            [{min(Xmin,Xmin0),max(Xmax,Xmax0)},
             {min(Ymin,Ymin0),max(Ymax,Ymax0)}]
        end,
    [{Xmin,Xmax},{Ymin,Ymax}] = lists:foldl(Measure, [{?HUGE,?TINY},{?HUGE,?TINY}], Areas0),
    Dx = Xmax - Xmin,
    Dy = Ymax - Ymin,
    Max = if Dx > Dy -> Dx; true -> Dy end,
    Scale  = 1 / Max,
    {Areas1,Positions0} = lists:mapfoldl(fun(#we{id=Id,name=Ch}=We0, Acc)->
                                [{Xmin0,Xmax0},{Ymin0,Ymax0}] = bbox(We0),
                                Dx0 = (Xmax0-Xmin0)*Scale,
                                Dy0 = (Ymax0-Ymin0)*Scale,
                                Size = {Dx0,Dy0},
                                We = We0#we{name=Ch#ch{size=Size}},
                                {We,[{Id,{-Xmin,-Ymin}}|Acc]}
                            end,[],Areas0),
    move_and_scale_charts(Areas1, lists:sort(Positions0), Scale, []);
place_areas(arrange, Areas0) ->
    Rotate = fun(#we{id=Id,name=Ch0}=We0, BBs) ->
		     {{Dx,Dy}=Size,Vs} = center(We0),
		     Ch = Ch0#ch{size=Size},
		     We = We0#we{vp=array:from_orddict(Vs),name=Ch},
		     {We,[{Dx,Dy,Id}|BBs]}
	     end,
    {Areas1,Sizes0} = lists:mapfoldl(Rotate, [], Areas0),
%    ?DBG("~p~n",[Sizes0]),    
    {Positions0, Max} = fill(Sizes0, [0,0]),
%    ?DBG("~p~n",[Positions0]),
    Scale  = 1 / max(Max),
    move_and_scale_charts(Areas1, lists:sort(Positions0), Scale, []).

bbox(#we{vp=VTab}) ->
    VL = array:sparse_to_orddict(VTab),
    {{_,Xmin},{_,Xmax},{_,Ymin},{_,Ymax}} = auv_util:maxmin(VL),
    [{Xmin,Xmax},{Ymin,Ymax}].

center(#we{vp=VTab}) ->
    VL = array:sparse_to_orddict(VTab),
    {{_,Xmin},{_,Xmax},{_,Ymin},{_,Ymax}} = auv_util:maxmin(VL),
    Dx = Xmax - Xmin,
    Dy = Ymax - Ymin,
    CX = Xmin + Dx / 2,
    CY = Ymin + Dy / 2,
    Vs = auv_util:moveAndScale(VL, -CX, -CY, 1, []),
    {{Dx,Dy}, Vs}.

fill(Areas, [0,0]) ->  %% First time
    Map = fun({W,H,Id}) when W > H ->
		     {{W,width}, H, Id};
	     ({W,H,Id}) ->
		  {{H,height}, W, Id}
	  end,
    SL0 = sort(map(Map, Areas)),
    [First|SL] = reverse(SL0),
    {Res,PX,PY} = insert(First, 0,0),
    fill(SL, PX,PY, [Res]);
fill(Areas, [PX,PY]) ->
    Map = fun({W,H,Id}) when W > H ->
		     {{W,width}, H, Id};
		({W,H,Id}) ->
		     {{H,height}, W, Id}
	     end,
    SL0 = sort(map(Map, Areas)),
    SL = reverse(SL0),
    fill(SL, PX,PY, []).

fill([], MaxX, MaxY, Res) ->
    {Res, [MaxX,MaxY]};
fill([Biggest|SL], MX0, MY0, Res0) ->
    {W0,H0} = case Biggest of {{W,width},H,_} -> {W,H}; {{H,height},W,_} -> {W,H} end,
    %% Calc possible places
    A1 = max([(W0 + MX0), max([H0,MY0])]),  %% Build Element to the right
    A2 = max([max([W0, MX0]), (MY0 + H0)]), %% Build Element on the top 
    if 
	A1 < A2 ->
	    {New, MX1, MY1} = insert(Biggest, MX0, 0),
	    if MY0 >= MY1 ->
		    {SL2, Res1} = fill_area(SL, W0,MY0-H0, MX0,MY1, [], [New|Res0]), 
		    fill(SL2, MX1, MY0, Res1);
	       MY1 > MY0 ->
		    {SL2, Res1} = fill_area(SL, MX0,MY1-MY0, 0,MY0, [], [New|Res0]), 
		    fill(SL2, MX1, MY1, Res1)
	    end;
	true ->	    
	    {New, MX1, MY1} = insert(Biggest, 0, MY0),
	    if MX0 >= MX1 ->
		    {SL2, Res1} = fill_area(SL, MX0-W0,H0, MX1,MY0, [], [New|Res0]), 
		    fill(SL2, MX0, MY1, Res1);
	       MX1 > MX0 ->
		    {SL2, Res1} = fill_area(SL, MX1-MX0,MY0, MX0,0, [], [New|Res0]), 
		    fill(SL2, MX1, MY1, Res1)
	       end
    end.

insert({{X,width}, Y, I},XP,YP) ->
    New = {I, {XP+X/2, YP+Y/2}},
    {New, XP+X, YP+Y};
insert({{Y,height}, X, I},XP,YP) ->
    New = {I, {XP+X/2, YP+Y/2}},
    {New, XP+X, YP+Y}.

fill_area([Sel = {{X0,width},Y0,_}|SL], MX, MY, XP,YP, UU, Res0) 
  when X0 =< MX, Y0 =< MY ->
    {New,_,_} = insert(Sel,XP,YP),
    {SL2, Res1}= fill_area(SL, MX-X0, MY, XP+X0, YP, [], Res0),
    fill_area(SL2, X0, MY-Y0, XP, YP+Y0, UU, [New|Res1]);
fill_area([Sel={{Y0,height},X0,_}|SL], MX, MY, XP,YP,UU, Res0) 
  when X0 =< MX, Y0 =< MY ->
    {New,_,_} = insert(Sel,XP,YP),
    {SL2, Res1} = fill_area(SL, MX,MY-Y0, XP, YP+Y0,[], Res0),
    fill_area(SL2, MX-X0, Y0, XP+X0, YP, UU, [New|Res1]);
fill_area([Nouse|SL], MaxX, MaxY, XP,YP, Unused, Res) ->
    fill_area(SL,MaxX,MaxY, XP,YP, [Nouse|Unused], Res);
fill_area([], _,_, _,_, Unused,Res) ->
    {reverse(Unused), Res}.

%%%%%%%%%%%%%%%%
move_and_scale_charts([We0|RA], [{C,{Cx,Cy}}|RP], S, Acc) ->
    Transform0 = e3d_mat:scale(S, S, 0.0),
    Transform = e3d_mat:mul(e3d_mat:translate(S*Cx, S*Cy, 0.0), Transform0),
    We = wings_we:transform_vs(Transform, We0),
    move_and_scale_charts(RA, RP, S, [{C,We}|Acc]);
move_and_scale_charts([], [], _, Acc) -> Acc.

rotate_area(Vs, #we{vp=Orig}=We) ->
    VTab = array:from_orddict(lists:sort(Vs)),
    Fs = wings_we:visible(We),
    [{_,Eds3}|_] = group_edge_loops(Fs,We),
    Eds4 = make_convex(reverse(Eds3), [], VTab),
    #be{vs=LV1,ve=LV2,dist=_Dist} = lists:last(lists:keysort(5, Eds4)),
    LV1P = array:get(LV1, VTab),
    LV2P = array:get(LV2, VTab),
    O1 = array:get(LV1, Orig),
    O2 = array:get(LV2, Orig),
    Normal = {NX,NY,NZ} = 
	try auv_mapping:chart_normal(Fs,We) catch throw:_ -> {0.0,0.0,1.0} end,
    ANX = abs(NX), ANY = abs(NY), ANZ = abs(NZ),
    Csys = if ANX > ANY, ANX > ANZ ->  csys(NX, Normal, {0.0,0.0,-1.0});
	      ANZ > ANY -> csys(NZ, Normal, {1.0,0.0,0.0});
	      true -> csys(NY, Normal, {1.0,0.0,0.0})
	   end,
    O11 = mul_point(O1, Csys), 
    O12 = mul_point(O2, Csys),
    RealAngle = math:atan2(element(2,O12)-element(2,O11),
			   element(1,O12)-element(1,O11)),
    Angle = math:atan2(element(2,LV2P)-element(2,LV1P),
 		       element(1,LV2P)-element(1,LV1P)),
    Rotate = Angle - RealAngle,    
    ?DBG("Angle ~p~n  P1 ~p~n  P2 ~p~n",  
 	 [Angle*180/math:pi(), 
 	  {auv_segment:map_vertex(LV1, (We#we.name)#ch.vmap), LV1P}, 
 	  {auv_segment:map_vertex(LV2, (We#we.name)#ch.vmap), LV2P}]),
    ?DBG("Real ~p ~p~n  ~p~n  RAngle ~p  => ~p~n",
 	 [O1,O2,{O11,O12},RealAngle*180/math:pi(),Rotate*180/math:pi()]),
    Rot = e3d_mat:rotate(-(Rotate*180/math:pi()), {0.0,0.0,1.0}),
    Res = [{Id,e3d_mat:mul_point(Rot, Vtx)} || {Id,Vtx} <- Vs],
    %%	    ?DBG("Rot angle ~p ~p~n", [Angle*180/math:pi(), Res]),
    Res.

mul_point(P, {X,Y,Z}) ->
    {e3d_vec:dot(P,X), e3d_vec:dot(P,Y),e3d_vec:dot(P,Z)}.

csys(Dir0,Z,X0) ->
    X1 = if Dir0 > 0.0 -> X0;
	    true ->e3d_vec:neg(X0)
	 end,
    Y = e3d_vec:cross(Z,X1),
    X = e3d_vec:cross(Y,Z),
    {e3d_vec:norm(X),e3d_vec:norm(Y),Z}.
		
-define(PI, 3.141592).
-define(ALMOSTPI, (?PI-(0.5/180*?PI))). %% cluster together straight lines

make_convex([This, Next|Rest], Acc, Vs) ->
    case calc_dir(This,Next,Vs) >= ?ALMOSTPI of
	true ->
	    New = #be{vs=This#be.vs, ve=Next#be.ve, 
		      edge=[This#be.edge,Next#be.edge],
		      dist=dist(This#be.vs,Next#be.ve,Vs)}, 
	    if Acc == [] ->
		    make_convex([New|Rest], Acc, Vs);
	       true ->
		    make_convex([hd(Acc),New|Rest], tl(Acc), Vs)
	    end;
	false ->
	    make_convex([Next|Rest], [This|Acc], Vs)
    end;
make_convex([This],Acc, Vs) ->
    [Next|Acc2] = lists:reverse(Acc),
    case calc_dir(This,Next,Vs) >= ?ALMOSTPI of
	true ->
	    New = #be{vs=This#be.vs, ve=Next#be.ve,
		      edge=[This#be.edge,Next#be.edge],
		      dist=dist(This#be.vs,Next#be.ve,Vs)},
	    Acc3 = reverse(Acc2),
	    make_convex([hd(Acc3),New], tl(Acc3), Vs);
	false ->
	    [This|Acc]
    end.
	          
%% Group edgeloops and return a list sorted by total dist.
%% [{TotDist, [{V1,V2,Edge,Dist},...]}, ...]
group_edge_loops(Fs, We = #we{name=#ch{emap=Emap}}) ->
    case auv_util:outer_edges(Fs, We, false) of
	[] -> [];
	Eds1 ->
	    Info = fun({Edge,Face},Tree) ->
			   Cut = gb_trees:is_defined(Edge,Emap),
			   case array:get(Edge, We#we.es) of
			       #edge{vs=V1,ve=V2,lf=Face} ->
				  Dist = dist(V1,V2,We#we.vp),
				  Be = #be{vs=V1,ve=V2,edge=Edge,face=Face,
					   cut=Cut,dist=Dist},
				   gb_trees:insert(V1,Be,Tree);
			      #edge{vs=V2,ve=V1,rf=Face} ->
				  Dist = dist(V1,V2,We#we.vp),
				  Be = #be{vs=V1,ve=V2,edge=Edge,face=Face,
					   cut=Cut,dist=Dist},
				   gb_trees:insert(V1,Be,Tree)
			  end
		   end,
	    Eds  = lists:foldl(Info, gb_trees:empty(), Eds1),
	    Loops = sort_edges(Eds),
%%	    io:format("Cuts ~p ~n",[Loops]),
	    Add = fun(#be{dist=Dist}, Acc) ->  Acc + Dist end,
	    SumLoops = [{lists:foldl(Add, 0, Loop), Loop} 
			|| Loop <- Loops],
	    lists:reverse(lists:sort(SumLoops))
    end.

calc_dir(#be{vs=V11,ve=V12},#be{vs=V12,ve=V22}, Vs) ->    
    C  = array:get(V12, Vs),
    V1 = array:get(V11, Vs),
    V2 = array:get(V22, Vs),
    {X1,Y1,_} = e3d_vec:sub(V1, C),
    {X2,Y2,_} = e3d_vec:sub(V2, C),
    Angle = case (math:atan2(Y1,X1) - math:atan2(Y2,X2)) of 
		A when A >= 0.0 ->
		    A;
		A -> 
		    2 * math:pi() + A
	    end,
%    ?DBG("Angle Vertex ~p Edges ~w : ~p-~p = ~p ~n",
%	[V12,{_E1,_E2},math:atan2(Y1,X1), math:atan2(Y2,X2),Angle]),
    Angle.
 
dist(V1, V2, Vs) ->
    e3d_vec:dist(array:get(V1, Vs), array:get(V2, Vs)).

%% Returns a list of loops 
sort_edges(Eds) ->
    {_V1, BE=#be{ve=V2}, EdsT0} = gb_trees:take_smallest(Eds),
    sort_edges(V2, EdsT0, [[BE]]).

sort_edges(V21, EdsT0, All = [Current|Acc]) ->
    case gb_trees:lookup(V21, EdsT0) of
	{value, BE = #be{ve=V22}} -> 
	    sort_edges(V22, gb_trees:delete(V21,EdsT0), 
		       [[BE|Current]|Acc]);
	none ->
	    try gb_trees:take_smallest(EdsT0) of
		{_, BE = #be{ve=V2}, EdsT1} ->
		    sort_edges(V2, EdsT1, [[BE]|All])
            catch _:_ -> %% Stop
		    All
	    end
    end.

%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%%%
%%% Bounding Box packing: MaxRects, Best Short Side Fit
%%%
%% UV island packing core. pack_maxrects/3 is the adapter used by wpc_autouv.

%%%
%%% Packing
%%%

%% pack_tile/2 gets [#{id, bounds := {X, Y, W, H}, fixed => boolean(), obb =>
%% {Angle, W, H}}] (fixed charts are obstacles) and returns
%% #{placements := [#{id, bounds, rotation}], unpacked, stats} | {error, Reason}.
%% A placement is applied with auv_util:place_chart/3.
pack_tile(Charts, Options) when is_list(Charts), is_map(Options) ->
    case auv_util:validate_options(Options) of
        {Gap, Margin, RotationStep, Profile, _Normalize, Origin} ->
            case validate_charts(Charts) of
                {error, _}=Error ->
                    Error;
                {Fixed, Movable} ->
                    pack_validated(Fixed, Movable, Gap, Margin,
                                   RotationStep, Profile, Origin)
            end;
        Error ->
            Error
    end;
pack_tile(_, _) ->
    {error, invalid_input}.

%%%
%%% Validation
%%%

valid_bounds({X, Y, W, H}) ->
    is_number(X) andalso is_number(Y) andalso
    is_number(W) andalso is_number(H) andalso (W > 0) andalso (H > 0);
valid_bounds(_) ->
    false.

validate_charts(Charts) ->
    validate_charts(Charts, #{}, [], []).

validate_charts([], _Seen, Fixed, Movable) ->
    {lists:reverse(Fixed), lists:reverse(Movable)};
validate_charts([#{id := Id, bounds := Bounds} = Chart | Rest],
                Seen, Fixed, Movable) ->
    IsFixed = maps:get(fixed, Chart, false),
    OBB = maps:get(obb, Chart, none),
    case {is_boolean(IsFixed), maps:is_key(Id, Seen),
          valid_bounds(Bounds), valid_obb(OBB)} of
        {true, false, true, true} ->
            {X, Y, W, H} = Bounds,
            Item = {Id, #rect{x = X, y = Y, w = W, h = H,
                              obb = OBB}},
            Seen1 = Seen#{Id => true},
            case IsFixed of
                true ->
                    validate_charts(Rest, Seen1, [Item | Fixed], Movable);
                false ->
                    validate_charts(Rest, Seen1, Fixed, [Item | Movable])
            end;
        {false, _, _, _} ->
            {error, invalid_chart};
        {_, true, _, _} ->
            {error, duplicate_id};
        {_, _, false, _} ->
            {error, invalid_chart_bounds};
        {_, _, _, false} ->
            {error, invalid_chart}
    end;
validate_charts(_, _Seen, _Fixed, _Movable) ->
    {error, invalid_chart}.

valid_obb(none) ->
    true;
valid_obb({Angle, W, H}) ->
    is_number(Angle) andalso is_number(W) andalso is_number(H) andalso
    (W > 0) andalso (H > 0);
valid_obb(_) ->
    false.

%%%
%%% Placement
%%%

pack_validated(Fixed, Movable, Gap, Margin, RotationStep, Profile,
               {OU, OV}) ->
    HalfGap = Gap / 2.0,
    Side = 1.0 - (2.0 * Margin),
    case Side > ?EPS of
        false ->
            {error, margin_exceeds_tile};
        true ->
            Area = #rect{x = OU + Margin - HalfGap,
                         y = OV + Margin - HalfGap,
                         w = Side + Gap,
                         h = Side + Gap},
            Free =
                lists:foldl(fun({_Id, Rect}, Acc) ->
                                Cut = subtract_from_free(Acc, expand(Rect, HalfGap)),
                                prune_free(Cut)
                            end, [Area], Fixed),
            {Placements, Unpacked} =
                maxrects_place_all(maxrects_sort(Movable), Free, Gap, HalfGap,
                          RotationStep, Profile, [], []),
            maxrects_result(Placements, Unpacked, Movable, Fixed)
    end.

%% Largest area first; the id makes the order deterministic.
maxrects_sort(Movable) ->
    Keyed = [{-(R#rect.w * R#rect.h), Id, R} || {Id, R} <- Movable],
    [{Id, R} || {_Key, Id, R} <- lists:sort(Keyed)].

%% Rotation candidates evaluated per chart.
maxrects_profile(fast) ->
    #{max_search => 1};
maxrects_profile(balanced) ->
    #{max_search => 4};
maxrects_profile(quality) ->
    #{max_search => 8};
maxrects_profile(max) ->
    #{max_search => 16}.

maxrects_place_all([], _Free, _Gap, _HalfGap, _RotationStep, _Profile,
          Placements, Unpacked) ->
    {lists:reverse(Placements), lists:reverse(Unpacked)};
maxrects_place_all([{Id, Rect} | Rest], Free, Gap, HalfGap,
          RotationStep, Profile, Placements, Unpacked) ->
    #{max_search := MaxSearch} = maxrects_profile(Profile),
    case best_position(Rect, Free, Gap, RotationStep, MaxSearch) of
        none ->
            %% Stays in place and keeps its box reserved.
            Original = expand(Rect, HalfGap),
            NewFree = prune_free(subtract_from_free(Free, Original)),
            maxrects_place_all(Rest, NewFree, Gap, HalfGap, RotationStep, Profile,
                      Placements, [Id | Unpacked]);
        {X, Y, ReservedW, ReservedH, Angle} ->
            Used = #rect{x = X, y = Y, w = ReservedW, h = ReservedH},
            Placement = #{id => Id,
                          bounds => {X + HalfGap, Y + HalfGap,
                                     max(0.0, ReservedW - Gap),
                                     max(0.0, ReservedH - Gap)},
                          rotation => Angle},
            NewFree = prune_free(subtract_from_free(Free, Used)),
            maxrects_place_all(Rest, NewFree, Gap, HalfGap, RotationStep, Profile,
                      [Placement | Placements], Unpacked)
    end.

best_position(Rect, Free, Gap, RotationStep, MaxSearch) ->
    RegularCandidates =
        [{Angle, W, H}
         || Angle <- auv_util:rotation_angles(RotationStep, MaxSearch),
            {W, H} <- [auv_util:rotated_bounds(Rect#rect.w,
                                                     Rect#rect.h, Angle)]],
    %% The OBB goes first: ukeysort keeps the first tuple of each angle.
    Candidates0 =
        case Rect#rect.obb of
            none ->
                RegularCandidates;
            {OBBAngle, OBBW, OBBH} ->
                [{OBBAngle, OBBW, OBBH} | RegularCandidates]
        end,
    Candidates =
        lists:append(
          [candidate_positions(W + Gap, H + Gap, Free, Angle)
           || {Angle, W, H}
                  <- auv_util:unique_orientations(Candidates0)]),
    case Candidates of
        [] ->
            none;
        _ ->
            unpack_candidate(lists:min(Candidates))
    end.

%% Best Short Side Fit: smallest short-side leftover; then long side, y, x, angle.
candidate_positions(W, H, Free, Angle) ->
    lists:filtermap(
        fun(F) ->
            Fits = (W =< (F#rect.w + ?EPS)) andalso (H =< (F#rect.h + ?EPS)),
            case Fits of
                true ->
                    LeftoverW = abs(F#rect.w - W),
                    LeftoverH = abs(F#rect.h - H),
                    Score = {min(LeftoverW, LeftoverH),
                                max(LeftoverW, LeftoverH),
                                F#rect.y, F#rect.x, Angle},
                    {true, {Score, F#rect.x, F#rect.y, W, H, Angle}};
                false ->
                    false
            end
        end, Free).

unpack_candidate({_Score, X, Y, W, H, Angle}) ->
    {X, Y, W, H, Angle}.

%%%
%%% Free rectangle management
%%%

subtract_from_free(Free, Used) ->
    lists:append([split_free(F, Used) || F <- Free]).

%% Maximal-rectangles split; the four resulting rectangles overlap on purpose.
split_free(Free, Used) ->
    case intersects(Free, Used) of
        false ->
            [Free];
        true ->
            X0 = Free#rect.x,
            Y0 = Free#rect.y,
            X1 = X0 + Free#rect.w,
            Y1 = Y0 + Free#rect.h,

            IX0 = max(X0, Used#rect.x),
            IY0 = max(Y0, Used#rect.y),
            IX1 = min(X1, Used#rect.x + Used#rect.w),
            IY1 = min(Y1, Used#rect.y + Used#rect.h),

            valid_free_rects([
                #rect{x = X0, y = Y0,
                      w = Free#rect.w, h = IY0 - Y0},
                #rect{x = X0, y = IY1,
                      w = Free#rect.w, h = Y1 - IY1},
                #rect{x = X0, y = Y0,
                      w = IX0 - X0, h = Free#rect.h},
                #rect{x = IX1, y = Y0,
                      w = X1 - IX1, h = Free#rect.h}
            ])
    end.

valid_free_rects(Rects) ->
    [R || R <- Rects, R#rect.w > ?EPS, R#rect.h > ?EPS].

%% Drops rectangles contained in another one.
prune_free(Free) ->
    prune_free(Free, []).

prune_free([], Acc) ->
    lists:reverse(Acc);
prune_free([Rect | Rest], Acc) ->
    case lists:any(fun(Other) -> contains(Other, Rect) end, Rest ++ Acc) of
        true -> prune_free(Rest, Acc);
        false -> prune_free(Rest, [Rect | Acc])
    end.

%%%
%%% Geometry helpers
%%%

expand(Rect, Amount) ->
    #rect{x = Rect#rect.x - Amount,
          y = Rect#rect.y - Amount,
          w = Rect#rect.w + (2.0 * Amount),
          h = Rect#rect.h + (2.0 * Amount)}.

contains(Outer, Inner) ->
    (Inner#rect.x >= (Outer#rect.x - ?EPS)) andalso
    (Inner#rect.y >= (Outer#rect.y - ?EPS)) andalso
    ((Inner#rect.x + Inner#rect.w) =< ((Outer#rect.x + Outer#rect.w) + ?EPS)) andalso
    ((Inner#rect.y + Inner#rect.h) =< ((Outer#rect.y + Outer#rect.h) + ?EPS)).

%% Touching edges do not count.
intersects(A, B) ->
    (A#rect.x < ((B#rect.x + B#rect.w) - ?EPS)) andalso
    ((A#rect.x + A#rect.w) > (B#rect.x + ?EPS)) andalso
    (A#rect.y < ((B#rect.y + B#rect.h) - ?EPS)) andalso
    ((A#rect.y + A#rect.h) > (B#rect.y + ?EPS)).

%%%
%%% Result
%%%

maxrects_result(Placements, Unpacked, Movable, Fixed) ->
    MovableArea = lists:sum([R#rect.w * R#rect.h || {_Id, R} <- Movable]),
    PackedArea = lists:sum([placement_area(P) || P <- Placements]),
    #{placements => Placements,
      unpacked => Unpacked,
      stats => #{movable => length(Movable),
                 fixed => length(Fixed),
                 packed => length(Placements),
                 unpacked => length(Unpacked),
                 movable_area => MovableArea,
                 packed_area => PackedArea}}.

placement_area(#{bounds := {_X, _Y, W, H}}) ->
    W * H.

%%%
%%%  Wings3D adapter
%%%

%% pack_maxrects(Charts, Movable, Options) -> Result | {error, Reason}
%% Charts: #we{} of one tile; Movable: all | [Id] (the others are obstacles).
%% Result = #{placed := [{Id, #we{}}], unpacked := [Id], degenerate := [Id],
%%           stats := #{}}; degenerate charts are also listed in unpacked.
%% It is the adapter used by wpc_autouv; options are validated by
%% auv_util:validate_options/1 (gap and margin are percent of
%% the tile side, the tile has its own origin).
%% With normalize, each movable chart gets its OBB as a rotation candidate;
%% with scale, charts are enlarged or reduced to fill the tile.
pack_maxrects(Charts, Movable, Options) ->
    Pack = fun(Cs) -> maxrects_charts(Cs, Movable, Options) end,
    auv_util:fit_scale(Pack, Charts, Movable, Options).

maxrects_charts(Charts, Movable, Options) ->
    Normalize = maps:get(normalize, Options, false),
    {Descs, Degenerate} =
        chart_descs(Charts, Movable, Normalize, [], []),
    case pack_tile(Descs, Options) of
        {error, _}=Error ->
            Error;
        #{placements := Placements,
          unpacked := Unpacked0,
          stats := Stats0} ->
            Wes = #{We#we.id => We || We <- Charts},
            Placed =
                [{Id, auv_util:place_chart(maps:get(Id, Wes), New,
                                                 Angle)}
                 || #{id := Id, bounds := New, rotation := Angle}
                    <- Placements],
            Unpacked = Unpacked0 ++ Degenerate,
            Stats = Stats0#{unpacked => length(Unpacked)},
            #{placed => Placed,
              unpacked => Unpacked,
              degenerate => Degenerate,
              stats => Stats}
    end.

chart_descs([We | Rest], Movable, Normalize, Descs, Degenerate) ->
    case chart_desc(We, Movable, Normalize) of
        degenerate ->
            case auv_util:is_movable(We#we.id, Movable) of
                true ->
                    chart_descs(Rest, Movable, Normalize, Descs,
                                [We#we.id | Degenerate]);
                false ->
                    chart_descs(Rest, Movable, Normalize, Descs, Degenerate)
            end;
        Desc ->
            chart_descs(Rest, Movable, Normalize, [Desc | Descs],
                        Degenerate)
    end;
chart_descs([], _Movable, _Normalize, Descs, Degenerate) ->
    {lists:reverse(Descs), lists:reverse(Degenerate)}.

chart_desc(#we{id=Id}=We, Movable, Normalize) ->
    case auv_util:chart_bbox(We) of
        degenerate ->
            degenerate;
        {X0, Y0, W, H} ->
            Fixed = not auv_util:is_movable(Id, Movable),
            Base = #{id => Id,
                     bounds => {X0, Y0, W, H},
                     fixed => Fixed},
            case Normalize andalso not Fixed of
                true ->
                    case auv_util:chart_obb(We) of
                        none -> Base;
                        OBB -> Base#{obb => OBB}
                    end;
                false ->
                    Base
            end
    end.

%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%%%
%%% Polygon packing: the outlines of the charts
%%%

%% Packs the charts of one tile using their outlines (holes included), so
%% small charts can sit inside the holes of bigger ones. poly_pack/2 is pure;
%% pack_polygon/3 is the adapter used by wpc_autouv, with the same contract
%% as pack_maxrects/3.
%%
%% poly_pack/2 gets Items = [#{id, poly, fixed => boolean()}] (poly from
%% poly_new/2; fixed items are obstacles) and the options of
%% pack_maxrects/3 plus 'order' (area | maxdim | bbox). It returns
%% #{placements, unpacked, critical, stats} | {error, Reason}.
%% A placement is #{id, rotation, delta}: rotation in degrees around the
%% center of the bounding box, then translation by delta
%% (see auv_util:transform_chart/3).
%%
%% Search: bottom-left fill on a conservative occupancy grid, verified with
%% the exact test, followed by a short exact compaction.
%% Charts that do not fit stay in place; 'critical' lists those still
%% overlapping another chart.

%%%
%%% Public API
%%%

poly_pack(Items, Options) when is_list(Items), is_map(Options) ->
    Order = maps:get(order, Options, maxdim),
    ValidOrder = lists:member(Order, [area, maxdim, bbox]),
    case auv_util:validate_options(Options) of
        {error, _} = Error ->
            Error;
        _ when not ValidOrder ->
            {error, invalid_options};
        Opts ->
            pack_valid(Items, Order, Opts)
    end;
poly_pack(_, _) ->
    {error, invalid_input}.

pack_valid(Items, Order, {_Gap, Margin, _Step, _Profile, _Normalize, _Origin} = Opts) ->
    Side = 1.0 - (2.0 * Margin),
    case Side > ?EPS of
        false ->
            {error, margin_exceeds_tile};
        true ->
            pack_checked(validate_items(Items), Order, Opts, Side)
    end.

pack_checked({error, _} = Error, _Order, _Opts, _Side) ->
    Error;
pack_checked({Fixed, Movable}, Order, Opts, Side) ->
    {Gap, Margin, RotationStep, Profile, Normalize, {OU, OV}} = Opts,
    X0 = OU + Margin,
    Y0 = OV + Margin,
    #{max_search := MaxSearch, grid := N, compact := Rounds} = profile_params(Profile),
    C = Side / N,
    Ctx = #{rect => {X0, Y0, X0 + Side, Y0 + Side},
            gap => Gap,
            step => RotationStep,
            max_search => MaxSearch,
            normalize => Normalize,
            n => N,
            c => C,
            compact => Rounds,
            g => max(0, ceil((Gap / C) - ?CEPS))},
    Obstacles = [Poly || {_Id, Poly} <- Fixed],
    Occ0 = lists:foldl(fun(P, Acc) ->
                               occ_add_global(P, Acc, Ctx)
                       end, erlang:make_tuple(N, 0), Obstacles),
    {Placements, Unpacked, Critical} =
        place_all(sort_movable(Movable, Order), Obstacles, Occ0, Ctx, [], [], []),
    Final = compact(Placements, Movable, Fixed, Unpacked, Ctx),
    Used = used_height(Final, Movable, Fixed, Y0),
    make_result(Final, Unpacked, Critical, Movable, Fixed, Used, Side).

%% Contours (auv_util:extract_polygons/1) -> {Items, Degenerate}.
%% Degenerate: movable charts without a usable outline.
to_items(Contours, Vtabs, Movable) ->
    lists:foldr(fun({Id, _} = Contour, {Items, Bad}) ->
                        Poly = contour_to_poly(Contour, maps:get(Id, Vtabs, undefined)),
                        IsMovable = auv_util:is_movable(Id, Movable),
                        add_item(Poly, Id, IsMovable, {Items, Bad})
                end, {[], []}, Contours).

add_item(#{} = Poly, Id, IsMovable, {Items, Bad}) ->
    Item = #{id => Id, poly => Poly, fixed => not IsMovable},
    {[Item | Items], Bad};
add_item({error, _}, Id, true, {Items, Bad}) ->
    {Items, [Id | Bad]};
add_item({error, _}, _Id, false, Acc) ->
    Acc.

%% Vertex ids -> {U,V} positions -> polygon.
contour_to_poly({_Id, none}, _Vtab) ->
    {error, no_contour};
contour_to_poly({_Id, {{_Perim, Outer}, Inners}}, Vtab) ->
    Holes = [uv_points(L, Vtab) || {_Perim1, L} <- Inners],
    poly_new(uv_points(Outer, Vtab), Holes).

uv_points(Vs, Vtab) ->
    [uv_point(array:get(V, Vtab)) || V <- Vs].

uv_point({U, V, _}) -> {U, V}.

%% Rotation (degrees) aligning the minimum-area OBB with the axes.
obb_rotation(#{outer := Outer}) ->
    case e3d_bv:convex_hull_2d(Outer) of
        Hull when length(Hull) >= 3 ->
            {Angle, _Area} = e3d_bv:min_area_obb_2d(Hull),
            -Angle + 0.0;
        _ ->
            none
    end.

%%%
%%% Validation
%%%

validate_items(Items) ->
    validate_items(Items, #{}, [], []).

validate_items([], _Seen, Fixed, Movable) ->
    {lists:reverse(Fixed), lists:reverse(Movable)};
validate_items([#{id := Id, poly := #{outer := _, holes := _, area := _,
                                       bbox := _} = Poly} = Item | Rest],
               Seen, Fixed, Movable) ->
    IsFixed = maps:get(fixed, Item, false),
    case {is_boolean(IsFixed), maps:is_key(Id, Seen)} of
        {false, _} ->
            {error, invalid_item};
        {_, true} ->
            {error, duplicate_id};
        {true, false} ->
            Seen1 = Seen#{Id => true},
            case IsFixed of
                true ->
                    validate_items(Rest, Seen1, [{Id, Poly} | Fixed], Movable);
                false ->
                    validate_items(Rest, Seen1, Fixed, [{Id, Poly} | Movable])
            end
    end;
validate_items(_, _Seen, _Fixed, _Movable) ->
    {error, invalid_item}.

%%%
%%% Packing
%%%

%% Grid cells per side, rotation candidates and compaction rounds.
profile_params(fast) ->
    #{max_search => 1, grid => 128, compact => 0};
profile_params(balanced) ->
    #{max_search => 4, grid => 192, compact => 1};
profile_params(quality) ->
    #{max_search => 8, grid => 256, compact => 2};
profile_params(max) ->
    #{max_search => 16, grid => 384, compact => 3}.

%% Placement order: area, longest bbox side (default) or bbox area.
sort_movable(Movable, Order) ->
    Keyed = [{-sort_key(Order, Poly), Id, Poly} || {Id, Poly} <- Movable],
    [{Id, Poly} || {_Key, Id, Poly} <- lists:sort(Keyed)].

sort_key(area, Poly) ->
    maps:get(area, Poly);
sort_key(Order, #{bbox := {X0, Y0, X1, Y1}}) ->
    case Order of
        maxdim -> max(X1 - X0, Y1 - Y0);
        bbox -> (X1 - X0) * (Y1 - Y0)
    end.

%% Top of the highest polygon, measured from the bottom of the usable area.
used_height(Placements, Movable, Fixed, Y0) ->
    MovMap = maps:from_list(Movable),
    PlacedTops = [top_of(placed_poly(maps:get(Id, MovMap), Rot, Delta))
                  || #{id := Id, rotation := Rot, delta := Delta} <- Placements],
    FixedTops = [top_of(P) || {_, P} <- Fixed],
    Tops = PlacedTops ++ FixedTops,
    case Tops of
        [] -> 0.0;
        _ -> max(0.0, lists:max(Tops) - Y0)
    end.

top_of(#{bbox := {_, _, _, Y1}}) ->
    Y1.

place_all([], _Obstacles, _Occ, _Ctx, Placements, Unpacked, Critical) ->
    {lists:reverse(Placements), lists:reverse(Unpacked),
     lists:reverse(Critical)};
place_all([{Id, Poly} | Rest], Obstacles, Occ, Ctx, Placements, Unpacked,
          Critical) ->
    Angles = rotation_candidates(Poly, Ctx),
    case best_placement(Poly, Angles, Obstacles, Occ, Ctx) of
        none ->
            %% Stays in place; 'critical' when it overlaps what is already placed.
            Critical1 = case overlaps_any(Poly, Obstacles) of
                            true -> [Id | Critical];
                            false -> Critical
                        end,
            Occ1 = occ_add_global(Poly, Occ, Ctx),
            place_all(Rest, [Poly | Obstacles], Occ1, Ctx, Placements,
                      [Id | Unpacked], Critical1);
        {Angle, Delta, Placed, X, Y, Rows} ->
            Placement = #{id => Id, rotation => Angle, delta => Delta},
            Occ1 = occ_add(Rows, X, Y, Occ, maps:get(n, Ctx)),
            place_all(Rest, [Placed | Obstacles], Occ1, Ctx,
                      [Placement | Placements], Unpacked, Critical)
    end.

overlaps_any(Poly, Obstacles) ->
    lists:any(fun(O) -> poly_collide(Poly, O, 0.0) end, Obstacles).

rotation_candidates(Poly, #{step := Step, max_search := MaxSearch,
                            normalize := Normalize}) ->
    Regular = auv_util:rotation_angles(Step, MaxSearch),
    %% OBB angle first.
    Obb = Normalize andalso obb_rotation(Poly),
    All = case Obb of
              false -> Regular;
              none -> Regular;
              Angle -> [Angle | Regular]
          end,
    dedup_angles(All).

dedup_angles(Angles) ->
    Unique = lists:foldl(fun(A, Acc) ->
                                 Seen = lists:any(fun(B) -> abs(A - B) < 1.0e-6 end, Acc),
                                 case Seen of
                                     true -> Acc;
                                     false -> [A | Acc]
                                 end
                         end, [], Angles),
    lists:reverse(Unique).

%% -> none | {Angle, {Dx, Dy}, PlacedPoly, X, Y, Rows}
best_placement(Poly, Angles, Obstacles, Occ, Ctx) ->
    Best = lists:foldl(fun(Angle, Acc) ->
                               try_angle(Angle, Acc, Poly, Obstacles, Occ, Ctx)
                       end, none, Angles),
    case Best of
        none ->
            none;
        {{_Top, _X, Angle1}, {Dx, Dy}, Rot1, X1, Y1, Rows1} ->
            {Angle1, {Dx, Dy}, poly_translate(Rot1, Dx, Dy),
             X1, Y1, Rows1}
    end.

%% After a fit, later angles only search up to the best top found.
try_angle(Angle, Acc, Poly, Obstacles, Occ, #{rect := {RX0, RY0, _, _}, c := C} = Ctx) ->
    Rot = poly_rotate(Poly, Angle),
    {BX0, BY0, BX1, BY1} = maps:get(bbox, Rot),
    W = BX1 - BX0,
    H = BY1 - BY0,
    P0 = poly_translate(Rot, -BX0, -BY0),
    TopLimit = case Acc of
                   none -> infinity;
                   {{T, _, _}, _, _, _, _, _} -> T
               end,
    case grid_search(P0, W, H, Obstacles, Occ, Ctx, TopLimit) of
        none ->
            Acc;
        {X, Y, Rows} ->
            LX = RX0 + (X * C),
            LY = RY0 + (Y * C),
            Cand = {{LY + H, LX, Angle}, {LX - BX0, LY - BY0}, Rot, X, Y, Rows},
            case Acc of
                none -> Cand;
                _ -> erlang:min(Acc, Cand)
            end
    end.

%%%
%%% Compaction
%%%

%% Slides each placed chart down, then left, while the exact test allows it.
%% Fixed and unpacked charts do not move.
compact(Placements, _Movable, _Fixed, _Unpacked, #{compact := 0}) ->
    Placements;
compact([], _Movable, _Fixed, _Unpacked, _Ctx) ->
    [];
compact(Placements, Movable, Fixed, Unpacked, #{compact := Rounds} = Ctx) ->
    MovMap = maps:from_list(Movable),
    Static = [P || {_Id, P} <- Fixed] ++ [maps:get(Id, MovMap) || Id <- Unpacked],
    Cur0 = maps:from_list([cur_entry(Pl, MovMap) || Pl <- Placements]),
    Order = compaction_order(Cur0),
    Cur = compact_rounds(Rounds, Order, Static, Cur0, Ctx),
    [with_delta(Pl, Cur) || Pl <- Placements].

cur_entry(#{id := Id, rotation := Rot, delta := Delta}, MovMap) ->
    {Id, {Delta, placed_poly(maps:get(Id, MovMap), Rot, Delta)}}.

%% Bottom-left first.
compaction_order(Cur) ->
    Keyed = [bottom_left_key(Id, P) || Id := {_, P} <- Cur],
    [Id || {_Y, _X, Id} <- lists:sort(Keyed)].

bottom_left_key(Id, #{bbox := {X0, Y0, _, _}}) ->
    {Y0, X0, Id}.

with_delta(#{id := Id} = Pl, Cur) ->
    {Delta, _} = maps:get(Id, Cur),
    Pl#{delta => Delta}.

placed_poly(Poly, Rot, {Dx, Dy}) ->
    poly_translate(poly_rotate(Poly, Rot), Dx, Dy).

compact_rounds(0, _Order, _Static, Cur, _Ctx) ->
    Cur;
compact_rounds(R, Order, Static, Cur, Ctx) ->
    {Cur1, Moved} = lists:foldl(fun(Id, Acc) ->
                                        compact_one(Id, Acc, Static, Ctx)
                                end, {Cur, 0.0}, Order),
    case Moved > 1.0e-9 of
        true -> compact_rounds(R - 1, Order, Static, Cur1, Ctx);
        false -> Cur1
    end.

compact_one(Id, {C, Mv}, Static, Ctx) ->
    {{Dx, Dy}, P} = maps:get(Id, C),
    Others = Static ++ [Q || I := {_, Q} <- C, I =/= Id],
    {P1, TY} = slide(P, down, Others, Ctx),
    {P2, TX} = slide(P1, left, Others, Ctx),
    case (TX + TY) > 0.0 of
        true -> {C#{Id => {{Dx - TX, Dy - TY}, P2}}, Mv + TX + TY};
        false -> {C, Mv}
    end.

%% -> {MovedPoly, Distance}. Tries the whole run, then steps that halve on failure.
slide(P, Dir, Others, #{rect := {RX0, RY0, _, _}, c := C, gap := Gap}) ->
    Smin = C / 8.0,
    {Tmax, Swept, Sx, Sy} = sweep(Dir, maps:get(bbox, P), {RX0, RY0}, C),
    case Tmax > Smin of
        false ->
            {P, 0.0};
        true ->
            Near = [O || O <- Others, box_near(Swept, maps:get(bbox, O), Gap)],
            Valid =
                fun(T) ->
                        M = poly_translate(P, Sx * T, Sy * T),
                        not lists:any(fun(O) -> poly_collide(M, O, Gap) end, Near)
                end,
            T = case Valid(Tmax) of
                    true -> Tmax;
                    false -> gallop(0.0, min(8.0 * C, Tmax), Smin, Tmax, Valid)
                end,
            case T > 0.0 of
                true -> {poly_translate(P, Sx * T, Sy * T), T};
                false -> {P, 0.0}
            end
    end.

%% Longest run in direction Dir, the box it sweeps and the unit step.
sweep(down, {BX0, BY0, BX1, BY1}, {_RX0, RY0}, C) ->
    T = min(BY0 - RY0, ?MAX_SLIDE * C),
    {T, {BX0, BY0 - T, BX1, BY1}, 0.0, -1.0};
sweep(left, {BX0, BY0, BX1, BY1}, {RX0, _RY0}, C) ->
    T = min(BX0 - RX0, ?MAX_SLIDE * C),
    {T, {BX0 - T, BY0, BX1, BY1}, -1.0, 0.0}.

gallop(T, S, Smin, _Tmax, _Valid) when S < Smin ->
    T;
gallop(T, S, Smin, Tmax, Valid) ->
    T2 = T + S,
    Ok = (T2 =< Tmax) andalso Valid(T2),
    case Ok of
        true -> gallop(T2, S, Smin, Tmax, Valid);
        false -> gallop(T, S / 2.0, Smin, Tmax, Valid)
    end.

%%%
%%% Occupancy grid
%%%

%% P0 has its bbox corner at the origin. -> none | {X, Y, Rows}
grid_search(P0, W, H, Obstacles, Occ, Ctx, TopLimit) ->
    #{rect := {RX0, RY0, RX1, RY1}, n := N, c := C} = Ctx,
    Fits = (W =< ((RX1 - RX0) + ?EPS)) andalso (H =< ((RY1 - RY0) + ?EPS)),
    Rows0 = case Fits of
                true -> raster(P0, 0.0, 0.0, C, N);
                false -> []
            end,
    case Rows0 of
        [] -> none;
        _ -> scan_rows(Rows0, P0, {W, H}, Obstacles, Occ, Ctx, TopLimit)
    end.

scan_rows(Rows0, P0, {W, H}, Obstacles, Occ, Ctx, TopLimit) ->
    #{rect := {RX0, RY0, RX1, RY1}, n := N, c := C, g := G, gap := Gap} = Ctx,
    Rows = dilate(Rows0, G),
    Xmax = max(0, floor((((RX1 - RX0) - W) / C) + ?CEPS)),
    Ymax0 = max(0, floor((((RY1 - RY0) - H) / C) + ?CEPS)),
    Ymax = case TopLimit of
               infinity -> Ymax0;
               _ -> min(Ymax0, floor((((TopLimit - H) - RY0) / C) + ?CEPS))
           end,
    Verify =
        fun(X, Y) ->
                fits(P0, RX0 + (X * C), RY0 + (Y * C), W, H, Obstacles, Gap)
        end,
    S = #{xmax => Xmax, ymax => Ymax,
          key => key_rows(Rows), all => order_rows(Rows),
          occ => Occ, g => G, n => N, verify => Verify},
    case scan(0, S, ?MAX_VERIFY) of
        none -> none;
        {X, Y} -> {X, Y, Rows0}
    end.

%% Bottom-up scan; key rows prefilter X, survivors get the full row test.
scan(Y, #{ymax := Ymax}, _Tries) when Y > Ymax ->
    none;
scan(Y, #{xmax := Xmax, key := Key, occ := Occ, g := G, n := N} = S,
     Tries) ->
    Cand = filter_rows(Key, Y, (1 bsl (Xmax + 1)) - 1, Occ, G, N),
    case try_cands(Cand, 0, Y, S, Tries) of
        {ok, X} -> {X, Y};
        {more, Tries1} -> scan(Y + 1, S, Tries1);
        stop -> none
    end.

try_cands(0, _X, _Y, _S, Tries) ->
    {more, Tries};
try_cands(Cand, X, Y,
          #{all := All, occ := Occ, g := G, n := N, verify := Verify} = S,
          Tries) ->
    case Cand band 1 of
        0 ->
            try_cands(Cand bsr 1, X + 1, Y, S, Tries);
        1 ->
            case free_at(All, X, Y, G, Occ, N) of
                false ->
                    try_cands(Cand bsr 1, X + 1, Y, S, Tries);
                true ->
                    case Verify(X, Y) of
                        true -> {ok, X};
                        false when Tries > 1 ->
                            try_cands(Cand bsr 1, X + 1, Y, S, Tries - 1);
                        false -> stop
                    end
            end
    end.

%% Removes from Cand the X values blocked on the key rows.
filter_rows(_Key, _Y, 0, _Occ, _G, _N) ->
    0;
filter_rows([], _Y, Cand, _Occ, _G, _N) ->
    Cand;
filter_rows([{R, _M, Runs} | Rest], Y, Cand, Occ, G, N) ->
    Yy = (Y + R) - G,
    case (Yy < 0) orelse (Yy >= N) of
        true ->
            filter_rows(Rest, Y, Cand, Occ, G, N);
        false ->
            case element(Yy + 1, Occ) of
                0 ->
                    filter_rows(Rest, Y, Cand, Occ, G, N);
                O ->
                    Cand1 = lists:foldl(fun({B0, Len}, C0) ->
                                                Blocked = shift(window_or(O, Len), G - B0),
                                                C0 band (bnot Blocked)
                                        end, Cand, Runs),
                    filter_rows(Rest, Y, Cand1, Occ, G, N)
            end
    end.

%% Full grid test at cell shift {X, Y}.
free_at([], _X, _Y, _G, _Occ, _N) ->
    true;
free_at([{R, M} | Rest], X, Y, G, Occ, N) ->
    Yy = (Y + R) - G,
    case (Yy < 0) orelse (Yy >= N) of
        true ->
            free_at(Rest, X, Y, G, Occ, N);
        false ->
            case element(Yy + 1, Occ) of
                0 ->
                    free_at(Rest, X, Y, G, Occ, N);
                O ->
                    case shift(M, X - G) band O of
                        0 -> free_at(Rest, X, Y, G, Occ, N);
                        _ -> false
                    end
            end
    end.

%% Bit x set when M has a set bit in [x, x+W-1].
window_or(M, W) ->
    window_or(M, 1, W).

window_or(R, Len, W) when Len * 2 =< W ->
    window_or(R bor (R bsr Len), Len * 2, W);
window_or(R, Len, W) when Len < W ->
    R bor (R bsr (W - Len));
window_or(R, _Len, _W) ->
    R.

%% Bit x set when M has a set bit in [x-W+1, x].
spread(M, W) ->
    spread(M, 1, W).

spread(R, Len, W) when Len * 2 =< W ->
    spread(R bor (R bsl Len), Len * 2, W);
spread(R, Len, W) when Len < W ->
    R bor (R bsl (W - Len));
spread(R, _Len, _W) ->
    R.

shift(M, S) when S >= 0 -> M bsl S;
shift(M, S) -> M bsr (-S).

%% Runs of set bits: [{Start, Length}].
runs(M) ->
    runs(M, 0, none, []).

runs(0, _I, none, Acc) ->
    lists:reverse(Acc);
runs(0, I, Start, Acc) ->
    lists:reverse([{Start, I - Start} | Acc]);
runs(M, I, Start, Acc) ->
    case {M band 1, Start} of
        {1, none} -> runs(M bsr 1, I + 1, I, Acc);
        {1, _} -> runs(M bsr 1, I + 1, Start, Acc);
        {0, none} -> runs(M bsr 1, I + 1, none, Acc);
        {0, _} -> runs(M bsr 1, I + 1, none, [{Start, I - Start} | Acc])
    end.

%% Up to five evenly spread rows with their runs.
key_rows(Rows) ->
    L = length(Rows),
    Sel = case L =< 5 of
              true ->
                  Rows;
              false ->
                  Idx = lists:usort([1 + ((I * (L - 1)) div 4)
                                     || I <- lists:seq(0, 4)]),
                  [lists:nth(K, Rows) || K <- Idx]
          end,
    [{R, M, runs(M)} || {R, M} <- Sel].

%% Rows most likely to collide first.
order_rows(Rows) when length(Rows) =< 3 ->
    Rows;
order_rows(Rows) ->
    First = hd(Rows),
    Last = lists:last(Rows),
    Len = length(Rows),
    Mid = lists:nth((Len div 2) + 1, Rows),
    [Mid, First, Last | (Rows -- [Mid, First, Last])].

%% Dilation by G cells; the result is offset by G in rows and bits.
dilate(Rows, 0) ->
    Rows;
dilate(Rows, G) ->
    W = (2 * G) + 1,
    Hmap = #{R => spread(M, W) || {R, M} <- Rows},
    {R0, _} = hd(Rows),
    {R1, _} = lists:last(Rows),
    lists:filtermap(fun(Rp) ->
                            Span = lists:seq(max(R0, Rp - (2 * G)), min(R1, Rp)),
                            M = lists:foldl(fun(R, Acc) ->
                                                    Acc bor maps:get(R, Hmap, 0)
                                            end, 0, Span),
                            case M of
                                0 -> false;
                                _ -> {true, {Rp, M}}
                            end
                    end, lists:seq(R0, R1 + (2 * G))).

%% Marks Rows of a chart placed at cell shift {X, Y}.
occ_add(Rows, X, Y, Occ, N) ->
    Full = (1 bsl N) - 1,
    lists:foldl(fun({R, M}, Acc) ->
                        Yy = Y + R,
                        case (Yy >= 0) andalso (Yy < N) of
                            true ->
                                Row0 = element(Yy + 1, Acc),
                                true = is_integer(Row0),
                                Row = Row0 bor ((M bsl X) band Full),
                                setelement(Yy + 1, Acc, Row);
                            false ->
                                Acc
                        end
                end, Occ, Rows).

%% Marks a polygon at its tile position.
occ_add_global(Poly, Occ, #{rect := {RX0, RY0, _, _}, c := C, n := N}) ->
    occ_add(raster(Poly, RX0, RY0, C, N), 0, 0, Occ, N).

%%%
%%% Rasterization
%%%

%% Conservative raster of the region on cells of side C from {OX, OY}:
%% [{Row, Mask}] clipped to the N x N grid; holes stay free.
raster(#{outer := Outer, holes := Holes}, OX, OY, C, N) ->
    Segs = lists:append([loop_segments(L) || L <- [Outer | Holes]]),
    {Bd, Cr} = lists:foldl(fun(S, Acc) ->
                                   raster_edge(S, OX, OY, C, N, Acc)
                           end, {#{}, #{}}, Segs),
    Rows = lists:usort(maps:keys(Bd) ++ maps:keys(Cr)),
    lists:filtermap(fun(J) ->
                            M0 = maps:get(J, Bd, 0),
                            M = span_mask(lists:sort(maps:get(J, Cr, [])), OX, C, N, M0),
                            case M of
                                0 -> false;
                                _ -> {true, {J, M}}
                            end
                    end, Rows).

loop_segments(Pts) ->
    lists:zip(Pts, tl(Pts) ++ [hd(Pts)]).

cell_lo(V) -> floor(V + ?CEPS).
cell_hi(V) -> ceil(V - ?CEPS) - 1.

range_mask(I0, I1) ->
    ((1 bsl (I1 - I0 + 1)) - 1) bsl I0.

span_mask([A, B | Rest], OX, C, N, Mask) ->
    I0 = max(0, cell_lo((A - OX) / C)),
    I1 = min(N - 1, cell_hi((B - OX) / C)),
    Mask1 = case I0 =< I1 of
                true -> Mask bor range_mask(I0, I1);
                false -> Mask
            end,
    span_mask(Rest, OX, C, N, Mask1);
span_mask(_, _OX, _C, _N, Mask) ->
    Mask.

raster_edge({{X1, Y1}, {X2, Y2}}, OX, OY, C, N, {Bd, Cr}) ->
    YMin = min(Y1, Y2),
    YMax = max(Y1, Y2),
    J0 = max(0, cell_lo((YMin - OY) / C)),
    J1 = min(N - 1, cell_hi((YMax - OY) / C)),
    raster_rows(J0, J1, {X1, Y1, X2, Y2}, {YMin, YMax}, {OX, OY, C, N},
                Bd, Cr).

raster_rows(J, J1, _E, _YR, _G, Bd, Cr) when J > J1 ->
    {Bd, Cr};
raster_rows(J, J1, {X1, Y1, X2, Y2} = E, {YMin, YMax} = YR,
            {OX, OY, C, N} = G, Bd, Cr) ->
    YA = max(YMin, OY + (J * C)),
    YB = min(YMax, OY + ((J + 1) * C)),
    {XA, XB} = case Y1 == Y2 of
                   true -> {X1, X2};
                   false -> {x_at(YA, X1, Y1, X2, Y2),
                             x_at(YB, X1, Y1, X2, Y2)}
               end,
    I0 = max(0, cell_lo((min(XA, XB) - OX) / C)),
    I1 = min(N - 1, cell_hi((max(XA, XB) - OX) / C)),
    Bd1 = case I0 =< I1 of
              true -> Bd#{J => maps:get(J, Bd, 0) bor range_mask(I0, I1)};
              false -> Bd
          end,
    YC = OY + ((J + 0.5) * C),
    Cr1 = case (Y1 > YC) =/= (Y2 > YC) of
              true -> Cr#{J => [x_at(YC, X1, Y1, X2, Y2)
                                | maps:get(J, Cr, [])]};
              false -> Cr
          end,
    raster_rows(J + 1, J1, E, YR, G, Bd1, Cr1).

x_at(Y, X1, Y1, X2, Y2) ->
    X1 + (((Y - Y1) * (X2 - X1)) / (Y2 - Y1)).

%%%
%%% Exact verification
%%%

%% Exact test against the obstacles whose bbox is near.
fits(P0, X, Y, W, H, Obstacles, Gap) ->
    Box = {X, Y, X + W, Y + H},
    Near = [O || O <- Obstacles, box_near(Box, maps:get(bbox, O), Gap)],
    case Near of
        [] ->
            true;
        _ ->
            Placed = poly_translate(P0, X, Y),
            not lists:any(fun(O) -> poly_collide(Placed, O, Gap) end, Near)
    end.

%% Same bbox filter as poly_collide/3.
box_near({AX0, AY0, AX1, AY1}, {BX0, BY0, BX1, BY1}, Gap) ->
    (AX0 < (BX1 + Gap)) andalso (AX1 > (BX0 - Gap)) andalso
    (AY0 < (BY1 + Gap)) andalso (AY1 > (BY0 - Gap)).

%%%
%%% Result
%%%

make_result(Placements, Unpacked, Critical, Movable, Fixed, Used, Side) ->
    PackedArea = lists:sum([movable_area(maps:get(id, P), Movable) || P <- Placements]),
    MovableArea = lists:sum([maps:get(area, P) || {_, P} <- Movable]),
    %% packed area / (full-width strip up to the highest top)
    Efficiency = case Used > ?EPS of
                     true -> PackedArea / (Used * Side);
                     false -> 0.0
                 end,
    #{placements => Placements,
      unpacked => Unpacked,
      critical => Critical,
      stats => #{movable => length(Movable),
                 fixed => length(Fixed),
                 packed => length(Placements),
                 unpacked => length(Unpacked),
                 movable_area => MovableArea,
                 packed_area => PackedArea,
                 used_height => Used,
                 efficiency => Efficiency}}.

movable_area(Id, Movable) ->
    {_, Poly} = lists:keyfind(Id, 1, Movable),
    maps:get(area, Poly).

%%%
%%%  Wings3D adapter
%%%

%% pack_polygon(Charts, Movable, Options) -> Result | {error, Reason}
%% Result = #{placed, unpacked, critical, stats}; charts come out transformed.
%% Fixed charts without outline block their bounding box.
%% With scale, charts are enlarged or reduced to fill the tile.
pack_polygon(Charts, Movable, Options) ->
    Pack = fun(Cs) -> polygon_charts(Cs, Movable, Options) end,
    auv_util:fit_scale(Pack, Charts, Movable, Options).

polygon_charts(Charts, Movable, Options) ->
    Contours = auv_util:extract_polygons(Charts),
    Vtabs = #{We#we.id => We#we.vp || We <- Charts},
    {Items0, Degenerate} = to_items(Contours, Vtabs, Movable),
    Items = Items0 ++ bbox_obstacles(Charts, Movable, Items0),
    case poly_pack(Items, Options) of
        {error, _} = Error ->
            Error;
        #{placements := Placements, unpacked := Unpacked0,
          critical := Critical, stats := Stats0} ->
            Wes = #{We#we.id => We || We <- Charts},
            Placed = [transformed(Pl, Wes) || Pl <- Placements],
            Unpacked = Unpacked0 ++ Degenerate,
            #{placed => Placed,
              unpacked => Unpacked,
              critical => Critical,
              degenerate => Degenerate,
              stats => Stats0#{unpacked => length(Unpacked)}}
    end.

transformed(#{id := Id, rotation := Rotation, delta := Delta}, Wes) ->
    {Id, auv_util:transform_chart(maps:get(Id, Wes), Rotation, Delta)}.

bbox_obstacles(Charts, Movable, Items) ->
    Have = [Id || #{id := Id} <- Items],
    lists:filtermap(fun(#we{id = Id} = We) ->
                            Skip = auv_util:is_movable(Id, Movable)
                                orelse lists:member(Id, Have),
                            bbox_item(Skip, Id, We)
                    end, Charts).

bbox_item(true, _Id, _We) ->
    false;
bbox_item(false, Id, We) ->
    case auv_util:chart_bbox(We) of
        degenerate ->
            false;
        {X, Y, W, H} ->
            Box = [{X, Y}, {X + W, Y}, {X + W, Y + H}, {X, Y + H}],
            case poly_new(Box, []) of
                #{} = Poly -> {true, #{id => Id, poly => Poly, fixed => true}};
                {error, _} -> false
            end
    end.

%%%
%%% Polygon geometry
%%%

%% A polygon is #{outer := [{U,V}], holes := [[{U,V}]]}; poly_new/2
%% normalizes it (outer CCW, holes CW, no repeated end point) and adds
%% area and bbox := {X0,Y0,X1,Y1}. The functions are pure.

%%%
%%% Construction
%%%

%% poly_new(Outer, Holes) -> Poly | {error, Reason}
poly_new(Outer0, Holes0) ->
    Outer1 = poly_clean(Outer0),
    Holes1 = [H || H0 <- Holes0, H <- [poly_clean(H0)], H =/= []],
    case Outer1 of
        [] ->
            {error, degenerate_outer};
        _ ->
            Outer = poly_orient(Outer1, ccw),
            Holes = [poly_orient(H, cw) || H <- Holes1],
            Poly = #{outer => Outer, holes => Holes},
            Poly#{area => poly_area(Poly), bbox => poly_bbox(Poly)}
    end.

%% Drops repeated points; loops with fewer than 3 points or no area are dropped.
poly_clean(Pts0) ->
    Pts1 = poly_dedup(Pts0),
    Pts = poly_close_loop(Pts1),
    case (length(Pts) >= 3) andalso (abs(poly_signed_area(Pts)) > ?EPS) of
        true -> Pts;
        false -> []
    end.

poly_close_loop([F | _] = L) when length(L) > 1 ->
    Last = lists:last(L),
    case poly_near(F, Last) of
        true -> lists:droplast(L);
        false -> L
    end;
poly_close_loop(L) ->
    L.

poly_dedup([A, B | R]) ->
    case poly_near(A, B) of
        true -> poly_dedup([A | R]);
        false -> [A | poly_dedup([B | R])]
    end;
poly_dedup(L) -> L.

poly_near({X1, Y1}, {X2, Y2}) ->
    (abs(X1 - X2) =< ?EPS) andalso (abs(Y1 - Y2) =< ?EPS).

poly_orient(Pts, Want) ->
    Is = case poly_signed_area(Pts) > 0.0 of true -> ccw; false -> cw end,
    case Is =:= Want of
        true -> Pts;
        false -> lists:reverse(Pts)
    end.

%% Shoelace; positive = CCW.
poly_signed_area(Pts) ->
    Next = tl(Pts) ++ [hd(Pts)],
    Terms = [(X1 * Y2) - (X2 * Y1) || {{X1, Y1}, {X2, Y2}} <- lists:zip(Pts, Next)],
    Sum = lists:sum(Terms),
    Sum / 2.0.

%% Region area (outer minus holes).
poly_area(#{outer := O, holes := Hs}) ->
    HolesArea = lists:sum([poly_signed_area(H) || H <- Hs]),
    poly_signed_area(O) + HolesArea.

poly_bbox(#{outer := O}) ->
    Xs = [X || {X, _} <- O],
    Ys = [Y || {_, Y} <- O],
    {lists:min(Xs), lists:min(Ys), lists:max(Xs), lists:max(Ys)}.

%%%
%%% Transformations
%%%

%% Counterclockwise rotation (degrees) around the bbox center.
poly_rotate(#{bbox := {X0, Y0, X1, Y1}} = P, Deg) ->
    poly_transform(P, Deg, {(X0 + X1) / 2.0, (Y0 + Y1) / 2.0}).

%% Rotation by Deg degrees around Center.
poly_transform(P, +0.0, _) -> P;
poly_transform(#{outer := O, holes := Hs}, Deg, {CX, CY}) ->
    R = (Deg * math:pi()) / 180.0,
    C = math:cos(R),
    S = math:sin(R),
    F = fun({X, Y}) ->
                DX = X - CX,
                DY = Y - CY,
                {(CX + (DX * C)) - (DY * S), (CY + (DX * S)) + (DY * C)}
        end,
    poly_rebuild([F(P) || P <- O], [[F(Q) || Q <- H] || H <- Hs]).

poly_translate(#{outer := O, holes := Hs}, Dx, Dy) ->
    F = fun({X, Y}) -> {X + Dx, Y + Dy} end,
    poly_rebuild([F(P) || P <- O], [[F(Q) || Q <- H] || H <- Hs]).

%% Orientation is preserved; only area and bbox are recomputed.
poly_rebuild(O, Hs) ->
    P = #{outer => O, holes => Hs},
    P#{area => poly_area(P), bbox => poly_bbox(P)}.

%%%
%%% Collision
%%%

%% collide/3: with Gap =< EPS touching is allowed and only overlap counts;
%% with Gap > EPS a minimum outline distance below Gap collides. A region
%% inside another (and not in a hole) always collides.
poly_collide(#{bbox := BA} = A, #{bbox := BB} = B, Gap) ->
    G = max(Gap, 0.0),
    case poly_bbox_overlap(BA, BB, G) of
        false -> false;
        true ->
            %% Only segments near the other bbox matter.
            M = G + ?BOXPAD,
            SA = poly_in_box(poly_segments(A), BB, M),
            SB = poly_in_box(poly_segments(B), BA, M),
            {Mode, Dist} = case G > ?EPS of
                               true -> {close, G - ?EPS};
                               false -> {cross, 0.0}
                           end,
            poly_any_pair(SA, SB, Mode, Dist) orelse poly_probe_inside(SA, B)
                orelse poly_probe_inside(SB, A)
    end.

poly_bbox_overlap({AX0, AY0, AX1, AY1}, {BX0, BY0, BX1, BY1}, G) ->
    (AX0 < (BX1 + G)) andalso (AX1 > (BX0 - G)) andalso
    (AY0 < (BY1 + G)) andalso (AY1 > (BY0 - G)).

poly_in_box(Segs, {X0, Y0, X1, Y1}, M) ->
    [S || {{AX, AY}, {BX, BY}} = S <- Segs,
          max(AX, BX) >= (X0 - M), min(AX, BX) =< (X1 + M),
          max(AY, BY) >= (Y0 - M), min(AY, BY) =< (Y1 + M)].

%% Directed edges of all loops.
poly_segments(#{outer := O, holes := Hs}) ->
    lists:append([poly_loop_segments(L) || L <- [O | Hs]]).

poly_loop_segments(Pts) ->
    lists:zip(Pts, tl(Pts) ++ [hd(Pts)]).

poly_seg_box({{AX, AY}, {BX, BY}}) ->
    {min(AX, BX), min(AY, BY), max(AX, BX), max(AY, BY)}.

poly_inflate(S, Dist) ->
    {X0, Y0, X1, Y1} = poly_seg_box(S),
    {X0 - Dist, Y0 - Dist, X1 + Dist, Y1 + Dist, S}.

%% True when a segment pair crosses (cross) or is closer than Dist (close);
%% the boxes prefilter the pairs.
poly_any_pair(SA, SB, Mode, Dist) ->
    Boxed = [poly_inflate(S, Dist) || S <- SB],
    lists:any(fun(S1) ->
                 {X0, Y0, X1, Y1} = poly_seg_box(S1),
                 lists:any(fun({BX0, BY0, BX1, BY1, S2}) ->
                               (X0 =< BX1) andalso (X1 >= BX0) andalso
                               (Y0 =< BY1) andalso (Y1 >= BY0) andalso
                               poly_pair_hit(Mode, Dist, S1, S2)
                           end, Boxed)
              end, SA).

poly_pair_hit(cross, _, S1, S2) ->
    poly_proper_cross(S1, S2);
poly_pair_hit(close, Dist, S1, S2) ->
    poly_seg_dist(S1, S2) < Dist.

%% Probe points just inside each edge; detects containment and coincident outlines.
poly_probe_inside(Segs, Poly) ->
    Idx = poly_index(Poly),
    lists:any(fun({{X1, Y1}, {X2, Y2}}) ->
                      DX = X2 - X1,
                      DY = Y2 - Y1,
                      L = math:sqrt((DX * DX) + (DY * DY)),
                      case L > ?EPS of
                          false -> false;
                          true ->
                              P = {((X1 + X2) / 2.0) - ((DY / L) * ?PROBE),
                                   ((Y1 + Y2) / 2.0) + ((DX / L) * ?PROBE)},
                              poly_in_index(P, Idx)
                      end
              end, Segs).

%% Y-band index of the segments, so a point only checks its band.
poly_index(#{bbox := {_, Y0, _, Y1}} = Poly) ->
    H = (Y1 - Y0) / ?BINS,
    Bin = fun(Y) when H > 0.0 -> max(0, min(?BINS - 1, floor((Y - Y0) / H)));
             (_) -> 0
          end,
    Map = lists:foldl(
                fun({{_, YA}, {_, YB}} = S, M) ->
                    Keys = lists:seq(Bin(min(YA, YB)), Bin(max(YA, YB))),
                    lists:foldl(fun(K, M1) ->
                                    M1#{K => [S | maps:get(K, M1, [])]}
                                end, M, Keys)
                    end, #{}, poly_segments(Poly)),
    {Map, Bin}.

poly_in_index({PX, PY}, {Map, Bin}) ->
    Hits =
        lists:foldl(fun({{X1, Y1}, {X2, Y2}}, N) ->
                        case (Y1 > PY) =/= (Y2 > PY) of
                            true ->
                                XI = X1 + (((PY - Y1) * (X2 - X1)) / (Y2 - Y1)),
                                case XI > PX of
                                    true -> N + 1;
                                    false -> N
                                end;
                            false -> N
                        end
                    end, 0, maps:get(Bin(PY), Map, [])),
    (Hits rem 2) =:= 1.

%%%
%%% Segments
%%%

poly_cross2({X1, Y1}, {X2, Y2}) -> (X1 * Y2) - (Y1 * X2).
poly_sub({X1, Y1}, {X2, Y2}) -> {X1 - X2, Y1 - Y2}.

%% Strict crossing; touching does not count.
poly_proper_cross({A, B}, {C, D}) ->
    D1 = poly_cross2(poly_sub(B, A), poly_sub(C, A)),
    D2 = poly_cross2(poly_sub(B, A), poly_sub(D, A)),
    D3 = poly_cross2(poly_sub(D, C), poly_sub(A, C)),
    D4 = poly_cross2(poly_sub(D, C), poly_sub(B, C)),
    ((poly_sgn(D1) * poly_sgn(D2)) < 0) andalso ((poly_sgn(D3) * poly_sgn(D4)) < 0).

poly_sgn(V) when V > ?EPS -> 1;
poly_sgn(V) when V < -?EPS -> -1;
poly_sgn(_) -> 0.

poly_seg_dist({A, B} = S1, {C, D} = S2) ->
    case poly_proper_cross(S1, S2) of
        true -> 0.0;
        false ->
            lists:min([poly_pt_seg(A, S2), poly_pt_seg(B, S2),
                       poly_pt_seg(C, S1), poly_pt_seg(D, S1)])
    end.

poly_pt_seg({PX, PY}, {{AX, AY}, {BX, BY}}) ->
    DX = BX - AX,
    DY = BY - AY,
    L2 = (DX * DX) + (DY * DY),
    T = case L2 > ?EPS of
            true ->
                Dot = ((PX - AX) * DX) + ((PY - AY) * DY),
                max(0.0, min(1.0, Dot / L2));
            false -> 0.0
        end,
    QX = AX + (T * DX),
    QY = AY + (T * DY),
    math:sqrt(((PX - QX) * (PX - QX)) + ((PY - QY) * (PY - QY))).
