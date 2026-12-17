%%
%%  auv_auto_cut.erl --
%%
%%     Automatic cuts (Auto Open) for the AutoUV segmentation window.
%%
%%  Copyright (c) 2026 Micheus
%%
%%  See the file "license.terms" for information on usage and redistribution
%%  of this file, and for a DISCLAIMER OF ALL WARRANTIES.
%%

-module(auv_auto_cut).
-export([open_cuts/2, defaults/0]).

-include_lib("wings/src/wings.hrl").

-define(TWO_PI, 6.283185307179586).
-define(THETA_FLOOR, 15.0).             %Degrees.
-define(THETA_FACTOR, 4.0).             %Times the median angle defect.
-define(THETA_CEIL, 60.0).             %Degrees. Always a cone above this.
-define(CREASE_LOW, 5.0).               %Degrees.
-define(CREASE_TOTAL, 45.0).            %Degrees.
-define(CREASE_MIN_VERTS, 8).
-define(CREASE_MAX_MEAN_DEGREE, 2.5).
-define(ANISOTROPY_MAX, 1.6).           %95% of the area, singular value ratio.
-define(HOLES_RANGE_FACTOR, 3.0).       %Range allowed with holes.
-define(SPLIT_MAX_DEPTH, 10).
-define(MIN_SPLIT_FACES, 8).
-define(BEND_WINDOW, 10).               %Window is 1/BEND_WINDOW of the levels.
-define(RIBBON_RATIO, 2).               %Length squared over area, at least.
-define(FILL_MAX, 0.35).                %Cut a bend below this fill ratio.
-define(BEND_START, 0.15).              %Share of the largest turn, at least.
-define(RANGE_LOW, 0.002).              %Share of the area ignored at each end.
-define(ANISOTROPY_Q, 0.99).            %Share of the area below the limit.
-define(JOIN_MAX_FACES, 20000).
-define(MERGE_CANDIDATES, 3).           %Neighbors tried for a small chart.
-define(MERGE_SHARE, 0.25).             %Border share a neighbor needs.
-define(SMALL_SLACK, 1.5).              %Range allowed for small regions.
-define(TINY, 1.0e-30).

-type opts() :: #{theta := float(),         %Cone angle, 0.0 = automatic.
                  sharp_angle := float(),   %Sharp edge angle, 0.0 = off.
                  edge_weight := float(),   %Sharp edge preference.
                  keep := boolean(),        %Marked edges and charts are kept.
                  scale := float(),         %Largest scale ratio, 0.0 = off.
                  min_faces := integer(),   %Smallest region of the split.
                  normal_angle := float(),  %Region normal angle, 0.0 = off.
                  bend_angle := float(),    %Cut bends above, 0.0 = off.
                  join_limit := integer(),  %No join above, 0 = off.
                  merge_faces := integer(), %Merge charts below, 0 = off.
                  keep_holes := boolean(),  %Holes of a chart are kept.
                  faces => gb_sets:set()}.  %Only these faces, default all.

-record(chart,
        {faces,                         %[Face]
         ed,                            %#{Edge => {Va,Vb,Lf,Rf}} inner edges
         cost,                          %#{Edge => Cost} inner edges
         adj,                           %#{Vertex => [{Vertex,Edge,Cost}]}
         bd,                            %#{Vertex => boundary edges at vertex}
         pre,                           %#{Edge => true} edges already cut
         defect}).                      %#{Vertex => AngleDefect} free vertices

-record(sg,                             %Faces of a chart and the edges not cut.
        {fv,                            %#{Face => [Vertex]} counter-clockwise
         nb,                            %#{Face => [{Face,Va,Vb,Edge}]}
         cl,                            %#{Face => NormalCluster}
         bend,                          %Bend angle in degrees
         minf}).                        %Smallest region

-record(reg,                            %Region of the scale split.
        {faces,                         %[[Face]]
         n,                             %Number of faces
         area,
         wsum,                          %Sum of area*scale
         lo,
         hi,
         cl,                            %Normal cluster
         ver}).

%%%
%%% Every chart is cut into a disk:
%%%
%%%  1. Cones (vertices with a large angle defect) are joined to the chart
%%%     boundary, or to the marked edges, and to each other by shortest paths.
%%%  2. A tree-cotree cut opens the remaining topology (handles, closed
%%%     surfaces). Dangling branches that do not end at a cone are pruned.
%%%  3. Every disk is unfolded (LSCM). While the scale of the unfolded faces
%%%     varies too much, or the unfolded chart overlaps itself, the chart is
%%%     divided (in regions of similar scale, or in two halves) and each
%%%     region is unfolded again. The region borders are cut.
%%%
%%% Sharp edges are cheaper to cut, and chains of sharp edges that carry
%%% curvature (the rim of a cylinder cap) count as cones.
%%%

-spec defaults() -> opts().
defaults() ->
    #{theta => 0.0, sharp_angle => 40.0, edge_weight => 0.6, keep => true,
      scale => 2.0, min_faces => 30, normal_angle => 35.0, bend_angle => 70.0,
      keep_holes => true, merge_faces => 200, join_limit => 0}.

%% open_cuts(Opts, We) -> {HardEdges, {ReportText, HardEdges} | none}
%%  The report belongs to the hard edges it was made for, it is not shown
%%  after they change.
open_cuts(Opts, We) ->
    wings_pb:start(?__(1, "Preparing")),
    try
        {Charts,Cuts0} = create(Opts, We),
        wings_pb:update(0.90, ?__(2, "Marking edges")),
        Cuts = cut_edges(Opts, Charts, Cuts0, We),
        wings_pb:update(0.97, ?__(3, "Making report")),
        case report(Opts, Charts, Cuts0, We) of
            none ->
                {Cuts,none};
            Report ->
                {Cuts,{report_text(Report),Cuts}}
        end
    of
        Result ->
            wings_pb:done(Result)
    catch
        Class:Reason:Stack ->
            wings_pb:done(),
            erlang:raise(Class, Reason, Stack)
    end.

report_text(#{charts:=Charts,effective:=Effective,tiny:=Tiny,seams:=Seams,
              aniso_med:=Med,aniso_p99:=P99,ratio_med:=RatioMed,ratio_p99:=RatioP99,
              compact:=Compact,convex:=Convex,faces_min:=FacesMin,
              faces_med:=FacesMed,faces_max:=FacesMax}) ->
    Line1 = io_lib:format(?__(1,"Islands: ~w (effective ~.1f)   Tiny: ~.1f%   Seams: ~.2f"),
                          [Charts,Effective,Tiny,Seams]),
    Line2 = io_lib:format(?__(2,"Anisotropy: median ~.3f, p99 ~.3f   Compactness: ~.2f   Convexity: ~.2f"),
                          [Med,P99,Compact,Convex]),
    Line3 = io_lib:format(?__(3,"Scale ratio: median ~.2f, p99 ~.2f   Faces: min ~w, median ~w, max ~w"),
                          [RatioMed,RatioP99,FacesMin,FacesMed,FacesMax]),
    lists:flatten([Line1,$\n,Line2,$\n,Line3]).

%% create(Opts, We) -> {Charts, Cuts}
%%  Same result as auv_segment:create/2.
-spec create(opts(), #we{}) -> {[[integer()]], gb_sets:set()}.
create(Opts, We) ->
    wings_pb:update(0.0, ?__(1, "Finding start charts")),
    {Charts0,Cuts0} = start_charts(Opts, We),
    wings_pb:update(0.1, ?__(2, "Finding start cuts")),
    NewCuts =
        lists:foldl(fun(Fs, Acc) ->
                        cut_chart(Fs, Cuts0, Opts, We) ++ Acc
                    end, [], Charts0),
    Cuts1 = gb_sets:union(Cuts0, gb_sets:from_list(NewCuts)),
    wings_pb:update(0.2, ?__(3, "Normalizing charts")),
    {Charts1,Cuts2} = auv_segment:normalize_charts(Charts0, Cuts1, We),
    {Charts2,Cuts3} =
        case Opts of
            #{scale:=Scale} when Scale > 1.0 ->
                wings_pb:update(0.3, ?__(4, "Splitting charts")),
                Seams =
                    lists:foldl(fun(Fs, Acc) ->
                                        split_chart(Fs, Cuts2, Opts, We) ++ Acc
                                end, [], Charts1),
                Cuts4 = gb_sets:union(Cuts2, gb_sets:from_list(Seams)),
                auv_segment:normalize_charts(Charts1, Cuts4, We);
            #{} ->
                {Charts1,Cuts2}
        end,
    wings_pb:update(0.9, ?__(5, "Merging small charts")),
    merge_small(Charts2, Cuts3, Opts, We).

%%%
%%% Small charts are merged into a neighbor when the union still unfolds
%%% as a disk inside the limits of the scale split.
%%%

merge_small(Charts, Cuts, #{merge_faces:=Min,scale:=Scale}=Opts, We)
  when Min > 0, Scale > 1.0 ->
    Delta = math:log(Scale),
    Parts = #{N => Fs || {N,Fs} <- lists:enumerate(0, Charts)},
    Lab = #{F => Id || Id := Fs <- Parts, F <- Fs},
    {Parts1,Cuts1} = merge_loop(Parts, Lab, Cuts, #{}, Opts, Delta, We),
    auv_segment:normalize_charts(maps:values(Parts1), Cuts1, We);
merge_small(Charts, Cuts, _, _) ->
    {Charts,Cuts}.

merge_loop(Parts, Lab, Cuts, Tried, #{merge_faces:=Min}=Opts, Delta, We) ->
    Sizes = [{length(Fs),Id} || Id := Fs <- Parts],
    Order = lists:sort([P || {N,_}=P <- Sizes, N < Min]),
    case merge_first(Order, Parts, Lab, Cuts, Tried, Opts, Delta, We) of
        {merged,Parts1,Lab1,Cuts1,Tried1} ->
            merge_loop(Parts1, Lab1, Cuts1, Tried1, Opts, Delta, We);
        none ->
            {Parts,Cuts}
    end.

merge_first([{Size,Id}|Order], Parts, Lab, Cuts, Tried0, Opts, Delta, We) ->
    Fs = maps:get(Id, Parts),
    Shared = shared_borders(Fs, Id, Lab, We),
    {_,Outer} = wings_face:inner_outer_edges(Fs, We),
    Total = length(Outer),
    Sizes = [{length(Es),J} || J := Es <- Shared],
    Ranked = lists:reverse(lists:sort(Sizes)),
    Best = lists:sublist(Ranked, ?MERGE_CANDIDATES),
    Cands = [J || {N,J} <- Best, N >= ?MERGE_SHARE*Total],
    case merge_candidates(Cands, Id, Size, Shared, Parts, Lab, Cuts, Tried0,
                          Opts, Delta, We) of
        {merged,_,_,_,_}=Merged ->
            Merged;
        {none,Tried} ->
            merge_first(Order, Parts, Lab, Cuts, Tried, Opts, Delta, We)
    end;
merge_first([], _, _, _, _, _, _, _) ->
    none.

merge_candidates([J|Js], Id, Size, Shared, Parts, Lab, Cuts, Tried,
                 Opts, Delta, We) ->
    Other = maps:get(J, Parts),
    OtherSize = length(Other),
    Edges = maps:get(J, Shared),
    Key = {min(Id, J),max(Id, J),Size,OtherSize},
    Skip = maps:is_key(Key, Tried) orelse Size+OtherSize > ?JOIN_MAX_FACES
        orelse not merge_allowed(Edges, maps:get(Id, Parts), Other, Opts, We),
    case Skip of
        true ->
            merge_candidates(Js, Id, Size, Shared, Parts, Lab, Cuts, Tried,
                             Opts, Delta, We);
        false ->
            Union = lists:sort(maps:get(Id, Parts) ++ Other),
            Cuts1 = gb_sets:subtract(Cuts, gb_sets:from_list(Edges)),
            Sg = chart_graph(Union, Cuts1, Opts#{normal_angle := 0.0}, We),
            case fits(Union, Sg, Delta, We) of
                true ->
                    Lab1 = maps:merge(Lab, maps:from_keys(Other, Id)),
                    Parts1 = maps:remove(J, Parts#{Id := Union}),
                    {merged,Parts1,Lab1,Cuts1,Tried};
                false ->
                    merge_candidates(Js, Id, Size, Shared, Parts, Lab, Cuts,
                                     Tried#{Key => true}, Opts, Delta, We)
            end
    end;
merge_candidates([], _, _, _, _, _, _, Tried, _, _, _) ->
    {none,Tried}.

%% Marked edges and material borders are kept when the marks are kept.
merge_allowed(Edges, Fs, Other, #{keep:=true}, #we{he=He}=We) ->
    Marked = [E || E <- Edges, gb_sets:is_member(E, He)],
    Marked =:= [] andalso
        wings_facemat:face(hd(Fs), We) =:= wings_facemat:face(hd(Other), We);
merge_allowed(_, _, _, #{}, _) ->
    true.

%% shared_borders(Fs, Id, Lab, We) -> #{Neighbor => [Edge]}
shared_borders(Fs, Id, Lab, We) ->
    {_,Outer} = wings_face:inner_outer_edges(Fs, We),
    Etab = We#we.es,
    lists:foldl(fun(E, Acc) ->
                    #edge{lf=Lf,rf=Rf} = array:get(E, Etab),
                    Left = maps:get(Lf, Lab, none),
                    Right = maps:get(Rf, Lab, none),
                    Other = case Left of
                                Id -> Right;
                                _ -> Left
                            end,
                    case Other of
                        none ->
                            Acc;
                        Id ->
                            Acc;
                        _ ->
                            Acc#{Other => [E|maps:get(Other, Acc, [])]}
                    end
                end, #{}, Outer).

%% cut_edges(Opts, Charts, Cuts, We) -> HardEdges
%%  The cuts plus the edges between two charts, so that the hard edges
%%  alone describe the result. When only some faces were cut, the hard edges
%%  elsewhere stay and the border of those faces is cut.
-spec cut_edges(opts(), [[integer()]], gb_sets:set(), #we{}) -> gb_sets:set().
cut_edges(#{faces:=Sel}, Charts, Cuts, #we{he=He}=We) ->
    {Inner,Outer} = wings_face:inner_outer_edges(gb_sets:to_list(Sel), We),
    Touching = gb_sets:from_list(Inner ++ Outer),
    Kept = gb_sets:subtract(He, Touching),
    gb_sets:union([Kept,all_cuts(Charts, Cuts, We),gb_sets:from_list(Outer)]);
cut_edges(#{}, Charts, Cuts, We) ->
    all_cuts(Charts, Cuts, We).

%%%
%%% Quality of the result.
%%%

%% report(Opts, Charts, Cuts, We) -> Report | none
%%  Report is #{charts, effective, tiny, seams, aniso_med, aniso_p99, compact,
%%  convex}. Effective is the chart count when all charts had the same area,
%%  tiny the percentage of the area in charts smaller than 0.1% of it, seams
%%  the cut length divided by the square root of the area, aniso the
%%  anisotropy of the faces, compact 4*Pi*Area/Perimeter^2 and convex
%%  Area/ConvexHullArea of the unfolded charts. Those are medians weighted by
%%  the area, except aniso_p99. faces_min, faces_med and faces_max are the
%%  number of faces of the smallest, the median and the largest chart.
-spec report(opts(), [[integer()]], gb_sets:set(), #we{}) -> map() | none.
report(Opts, Charts, Cuts, We) ->
    Areas = [lists:sum([wings_face:area(F, We) || F <- Fs]) || Fs <- Charts],
    Total = lists:sum(Areas),
    case Total > ?TINY of
        true ->
            report(Opts, Charts, Areas, Total, Cuts, We);
        false ->
            none
    end.

report(Opts, Charts, Areas, Total, Cuts, We) ->
    SgOpts = Opts#{normal_angle := 0.0},
    Shapes = [chart_shape(Fs, Cuts, SgOpts, We) || Fs <- Charts],
    Pairs = lists:zip(Shapes, Areas),
    Weighted = [{Shape,A} || {Shape,A} <- Pairs, Shape =/= none],
    AnisoLists = [maps:get(aniso, Shape) || {Shape,_} <- Weighted],
    Anisos = lists:sort(lists:append(AnisoLists)),
    AnisoArea = lists:sum([A || {_,A} <- Anisos]),
    Median =
        fun(Key) ->
            Values = [{maps:get(Key, Shape),A} || {Shape,A} <- Weighted],
            Sorted = lists:sort(Values),
            Sum = lists:sum([A || {_,A} <- Sorted]),
            area_quantile(Sorted, 0.5*Sum, 0.0)
        end,
    Ratios = lists:sort([{maps:get(ratio, Shape),A} || {Shape,A} <- Weighted]),
    RatioArea = lists:sum([A || {_,A} <- Ratios]),
    Entropy = lists:sum([A/Total * math:log(A/Total) || A <- Areas, A > ?TINY]),
    TinyArea = lists:sum([A || A <- Areas, A < 0.001*Total]),
    Sizes = lists:sort([length(Fs) || Fs <- Charts]),
    #{charts => length(Charts),
      effective => math:exp(-Entropy),
      tiny => 100.0 * TinyArea / Total,
      seams => seam_length(Charts, Cuts, We) / math:sqrt(Total),
      aniso_med => area_quantile(Anisos, 0.5*AnisoArea, 0.0),
      aniso_p99 => area_quantile(Anisos, ?ANISOTROPY_Q*AnisoArea, 0.0),
      ratio_med => area_quantile(Ratios, 0.5*RatioArea, 0.0),
      ratio_p99 => area_quantile(Ratios, ?ANISOTROPY_Q*RatioArea, 0.0),
      compact => Median(compact),
      convex => Median(convex),
      faces_min => hd(Sizes),
      faces_med => lists:nth((length(Sizes)+1) div 2, Sizes),
      faces_max => lists:last(Sizes)}.

%% chart_shape(Faces, Cuts, Opts, We) -> #{aniso,ratio,compact,convex} | none
%%  aniso is [{Anisotropy,Area}] of the faces, ratio the scale range.
chart_shape(Fs, Cuts, Opts, We) ->
    Sg = chart_graph(Fs, Cuts, Opts, We),
    {Vs,Idx,Tris,Bnd,_} = sheet(Fs, Sg, We),
    case pinned(Bnd, Vs) of
        none ->
            none;
        {Pins,PinPos} ->
            case libigl:lscm(array:to_list(Vs), Tris, Pins, PinPos) of
                UVs when is_list(UVs) ->
                    unfolded_shape(Fs, Idx, Vs, Tris, array:from_list(UVs));
                _ ->
                    none
            end
    end.

unfolded_shape(Fs, Idx, Vs, Tris, Uv) ->
    Raw = [face_scale(F, maps:get(F, Idx), Vs, Uv) || F <- Fs],
    Pos = fun(I) -> seg_point(array:get(I, Uv)) end,
    Area = lists:sum([tri_area(Pos(I), Pos(J), Pos(K)) || [I,J,K] <- Tris]),
    Border = border_edges(Idx),
    Perimeter = lists:sum([e3d_vec:dist(Pos(A), Pos(B)) || {A,B} <- Border]),
    Ends = lists:append([[A,B] || {A,B} <- Border]),
    Hull = hull_area(lists:usort([Pos(I) || I <- Ends])),
    Total = lists:sum([A || {_,{_,A,_}} <- Raw]),
    Mean = lists:sum([L*A || {_,{L,A,_}} <- Raw]) / max(Total, ?TINY),
    #{aniso => [{An,A} || {_,{_,A,An}} <- Raw],
      ratio => math:exp(log_range(Raw, Total, Mean)),
      compact => 4.0*math:pi()*Area / max(Perimeter*Perimeter, ?TINY),
      convex => min(1.0, Area / max(Hull, ?TINY))}.

tri_area({Ax,Ay,_}, {Bx,By,_}, {Cx,Cy,_}) ->
    abs((Bx-Ax)*(Cy-Ay) - (Cx-Ax)*(By-Ay)) / 2.0.

%% Area of the convex hull of points on the plane (Andrew's monotone chain).
hull_area(Points) when length(Points) < 3 ->
    0.0;
hull_area(Points) ->
    Lower = lists:foldl(fun hull_add/2, [], Points),
    Upper = lists:foldl(fun hull_add/2, [], lists:reverse(Points)),
    Hull = tl(Lower) ++ tl(Upper),
    Next = tl(Hull) ++ [hd(Hull)],
    Cross = [Ax*By - Bx*Ay || {{Ax,Ay,_},{Bx,By,_}} <- lists:zip(Hull, Next)],
    abs(lists:sum(Cross)) / 2.0.

hull_add(P, [B,A|T]) ->
    case hull_cross(A, B, P) =< 0.0 of
        true -> hull_add(P, [A|T]);
        false -> [P,B,A|T]
    end;
hull_add(P, Stack) ->
    [P|Stack].

hull_cross({Ax,Ay,_}, {Bx,By,_}, {Cx,Cy,_}) ->
    (Bx-Ax)*(Cy-Ay) - (By-Ay)*(Cx-Ax).

%% Length of the edges that cut the surface: the borders of the charts and
%% the cuts inside them, each counted once.
seam_length(Charts, Cuts, #we{es=Etab,vp=Vp,holes=Holes}=We) ->
    Add =
        fun(Fs, Acc) ->
            {Inner,Outer} = wings_face:inner_outer_edges(Fs, We),
            Slits = [E || E <- Inner, gb_sets:is_member(E, Cuts)],
            gb_sets:union(gb_sets:from_list(Outer ++ Slits), Acc)
        end,
    Seams = lists:foldl(Add, gb_sets:empty(), Charts),
    Length =
        fun(E, Sum) ->
            #edge{vs=Va,ve=Vb,lf=Lf,rf=Rf} = array:get(E, Etab),
            case lists:member(Lf, Holes) orelse lists:member(Rf, Holes) of
                true -> Sum;
                false -> Sum + e3d_vec:dist(array:get(Va, Vp), array:get(Vb, Vp))
            end
        end,
    gb_sets:fold(Length, 0.0, Seams).

all_cuts(Charts, Cuts, We) ->
    Owner = lists:foldl(fun(Fs, Acc) ->
                            lists:foldl(fun(F, A) -> A#{F => Fs} end, Acc, Fs)
                        end, #{}, Charts),
    Etab = We#we.es,
    Borders =
        lists:foldl(fun(Fs, Acc) ->
                        {_,Outer} = wings_face:inner_outer_edges(Fs, We),
                        [E || E <- Outer, between_charts(E, Owner, Etab)] ++ Acc
                    end, [], Charts),
    gb_sets:union(Cuts, gb_sets:from_list(Borders)).

between_charts(E, Owner, Etab) ->
    #edge{lf=Lf,rf=Rf} = array:get(E, Etab),
    maps:is_key(Lf, Owner) andalso maps:is_key(Rf, Owner).

start_charts(#{keep:=true}=Opts, #we{he=He}=We) ->
    Charts0 = auv_segment:segment_by_material(We),
    Charts = drop_holes(selected(Opts, Charts0), We),
    auv_segment:normalize_charts(Charts, He, We);
start_charts(#{keep:=false}=Opts, #we{mirror=Mirror}=We) ->
    Vis = lists:delete(Mirror, wings_we:visible(We)),
    Charts = drop_holes(selected(Opts, [Vis]), We),
    auv_segment:normalize_charts(Charts, gb_sets:empty(), We).

selected(#{faces:=Sel}, Charts) ->
    In = fun(F) -> gb_sets:is_member(F, Sel) end,
    [lists:filter(In, Fs) || Fs <- Charts];
selected(#{}, Charts) ->
    Charts.

drop_holes(Charts0, #we{holes=Holes0}) ->
    Holes = ordsets:from_list(Holes0),
    Charts = [ordsets:subtract(Fs, Holes) || Fs <- Charts0],
    [Fs || Fs <- Charts, Fs =/= []].

%%%
%%% Cut one chart. Returns the new cut edges.
%%%

cut_chart(Faces, Cuts, Opts, We) ->
    #{theta:=Theta0,sharp_angle:=Sharp,edge_weight:=Weight} = Opts,
    {Inner,Outer} = wings_face:inner_outer_edges(Faces, We),
    Etab = We#we.es,
    Ed = maps:from_list([inner_edge(E, Etab) || E <- Inner]),
    Bd = boundary_counts(Outer, Etab),
    PreEs = [E || E <- Inner, gb_sets:is_member(E, Cuts)],
    Pre = maps:from_keys(PreEs, true),
    Fixed = maps:merge(Bd, edge_vertices(PreEs, Ed)),
    Normals = #{F => wings_face:normal(F, We) || F <- Faces},
    Sums = angle_sums(Faces, We),
    Defect = free_defects(Sums, Fixed),
    Cost = edge_costs(Ed, Normals, We#we.vp, Weight),
    Adj = adjacency(Ed, Cost, Pre),
    Theta = cone_threshold(Theta0, Defect),
    Cones0 = cones(Theta, Sharp, Defect, Ed, Normals),
    Ch = #chart{faces=Faces,ed=Ed,cost=Cost,adj=Adj,bd=Bd,pre=Pre,defect=Defect},
    Src0 = maps:keys(Fixed),
    case Src0 =:= [] andalso map_size(Defect) =:= 0 of
        true ->
            [];
        false ->
            Chi0 = map_size(Sums) - map_size(Ed) + length(Faces),
            {Cones,Src1} = roots(Cones0, Src0, Chi0, Ch),
            {Tree,Src} = connect_cones(Cones, Src1, Adj),
            Holes = maps:get(keep_holes, Opts) andalso has_holes(Ch, Cuts, Opts, We)
                andalso holes_fit(Faces, Tree, Cuts, Opts, We),
            case Holes of
                true ->
                    Tree;
                false ->
                    CutSet = maps:merge(Pre, maps:from_keys(Tree, true)),
                    Graph = cotree_graph(Ch, CutSet, Src),
                    Pruned = prune_graph(Graph, Cones, Ch),
                    [E || E <- maps:keys(Pruned), not maps:is_key(E, Pre)]
            end
    end.

%% A chart with several borders and no handles is a disk with holes. The
%% cotree stage would join the borders with cuts, but it can be unfolded
%% as it is.
has_holes(#chart{faces=Faces,bd=Bd}, Cuts, Opts, We) when map_size(Bd) > 0 ->
    Sg = chart_graph(Faces, Cuts, Opts#{normal_angle := 0.0}, We),
    {_,Idx,_,_,Chi} = sheet(Faces, Sg, We),
    Parent =
        lists:foldl(fun({A,B}, P) ->
                        uf_union(A, B, P)
                    end, #{}, border_edges(Idx)),
    Loops = border_loops(maps:keys(Parent), Parent, sets:new()),
    Loops > 1 andalso Chi =:= 2 - Loops;
has_holes(#chart{}, _, _, _) ->
    false.

%% The holes stay only when the chart unfolds well with them, so a tube
%% is still cut open.
holes_fit(Faces, Tree, Cuts, #{scale:=Scale}=Opts, We) when Scale > 1.0 ->
    Cut = gb_sets:union(Cuts, gb_sets:from_list(Tree)),
    Sg = chart_graph(Faces, Cut, Opts#{normal_angle := 0.0}, We),
    Delta = math:log(Scale),
    case scale_field(Faces, Sg, Delta, We) of
        {ok,{_,Range,Aniso,false,_},_} ->
            Range =< ?HOLES_RANGE_FACTOR*Delta andalso Aniso =< ?ANISOTROPY_MAX;
        _ ->
            false
    end;
holes_fit(_, _, _, _, _) ->
    false.

border_loops([V|Vs], Parent, Roots) ->
    {Root,P} = uf_find(V, Parent),
    border_loops(Vs, P, sets:add_element(Root, Roots));
border_loops([], _, Roots) ->
    sets:size(Roots).

%%%
%%% Split a chart where the scale of the unfolded faces varies too much.
%%% Returns the new cut edges.
%%%

split_chart(Faces, Cuts, Opts, We) ->
    #{scale:=Scale,min_faces:=MinFaces,join_limit:=Limit} = Opts,
    Sg = chart_graph(Faces, Cuts, Opts, We),
    Delta = math:log(Scale),
    Regions = split_regions([{Faces,0}], Sg, Delta, MinFaces, We, []),
    case Regions of
        [_] ->
            [];
        [_|_] ->
            Joined = join_regions(Regions, Sg, Delta, Limit, We),
            seams(Joined, Sg)
    end.

chart_graph(Faces, Cuts, Opts, We) ->
    {Inner,_} = wings_face:inner_outer_edges(Faces, We),
    Etab = We#we.es,
    Fv = #{F => wings_face:vertices_ccw(F, We) || F <- Faces},
    Add =
        fun(E, Acc0) ->
            case gb_sets:is_member(E, Cuts) of
                true ->
                    Acc0;
                false ->
                    #edge{vs=Va,ve=Vb,lf=Lf,rf=Rf} = array:get(E, Etab),
                    Acc = add_neighbor(Lf, {Rf,Va,Vb,E}, Acc0),
                    add_neighbor(Rf, {Lf,Va,Vb,E}, Acc)
            end
        end,
    Nb = lists:foldl(Add, #{}, Inner),
    #{normal_angle:=Angle,bend_angle:=Bend,min_faces:=MinFaces} = Opts,
    Sg = #sg{fv=Fv,nb=Nb,cl=#{},bend=Bend,minf=MinFaces},
    Sg#sg{cl=normal_clusters(Faces, Sg, Angle, We)}.

%% Regions of faces whose normals stay within Angle of the mean normal.
normal_clusters(_, _, Angle, _) when Angle =< 0.0 ->
    #{};
normal_clusters(Faces, Sg, Angle, We) ->
    Cos = math:cos(radians(Angle)),
    Normals = #{F => wings_face:normal(F, We) || F <- Faces},
    grow_clusters(Faces, Normals, Sg, Cos, #{}, 0).

grow_clusters([F|Fs], Normals, Sg, Cos, Cl0, Id) ->
    case Cl0 of
        #{F := _} ->
            grow_clusters(Fs, Normals, Sg, Cos, Cl0, Id);
        #{} ->
            N = maps:get(F, Normals),
            Cl = grow_cluster([F], {N,N}, Id, Normals, Sg, Cos, Cl0#{F => Id}),
            grow_clusters(Fs, Normals, Sg, Cos, Cl, Id+1)
    end;
grow_clusters([], _, _, _, Cl, _) ->
    Cl.

grow_cluster([F|Todo], Mean0, Id, Normals, Sg, Cos, Cl0) ->
    {New,Mean,Cl} =
        lists:foldl(fun({G,_,_,_}, {Acc,{Sum,Dir}=M,C}) ->
                        Ng = maps:get(G, Normals),
                        Free = not maps:is_key(G, C),
                        case Free andalso e3d_vec:dot(Ng, Dir) >= Cos of
                            true ->
                                Sum1 = e3d_vec:add(Sum, Ng),
                                {[G|Acc],{Sum1,e3d_vec:norm(Sum1)},C#{G => Id}};
                            false ->
                                {Acc,M,C}
                        end
                    end, {[],Mean0,Cl0}, neighbors(F, Sg)),
    grow_cluster(New++Todo, Mean, Id, Normals, Sg, Cos, Cl);
grow_cluster([], _, _, _, _, _, Cl) ->
    Cl.

add_neighbor(F, Nbr, Map) ->
    maps:update_with(F, fun(L) -> [Nbr|L] end, [Nbr], Map).

neighbors(F, #sg{nb=Nb}) ->
    maps:get(F, Nb, []).

split_regions([{Fs,Depth}|Todo], Sg, Delta, MinFaces, We, Done) ->
    Done1 = Depth >= ?SPLIT_MAX_DEPTH orelse length(Fs) < ?MIN_SPLIT_FACES,
    case Done1 orelse scale_field(Fs, Sg, Delta, We) of
        true ->
            split_regions(Todo, Sg, Delta, MinFaces, We, [Fs|Done]);
        {ok,Field,_} ->
            case region_split(Fs, Field, Sg, Delta, MinFaces) of
                [_] ->
                    split_regions(Todo, Sg, Delta, MinFaces, We, [Fs|Done]);
                Parts when is_list(Parts) ->
                    New = [{P,Depth+1} || P <- Parts],
                    split_regions(New++Todo, Sg, Delta, MinFaces, We, Done);
                accept ->
                    split_regions(Todo, Sg, Delta, MinFaces, We, [Fs|Done])
            end;
        none ->
            split_regions(Todo, Sg, Delta, MinFaces, We, [Fs|Done])
    end;
split_regions([], _, _, _, _, Done) ->
    Done.

region_split(Fs, {Field,Range,Aniso,Overlap,Bend}, Sg, Delta, MinFaces) ->
    Small = length(Fs) < 2*MinFaces,
    Fine = Small orelse (Range =< Delta andalso Aniso =< ?ANISOTROPY_MAX),
    case Fine andalso not Overlap of
        true when Bend =:= [] ->
            accept;
        true ->
            Bend;
        false ->
            Parts = case Fine of
                        true -> [Fs];
                        false -> partition(Fs, Field, Sg, Delta, MinFaces)
                    end,
            case {Parts,Overlap} of
                {[_],true} -> bisect(Fs, Sg);
                {_,_} -> Parts
            end
    end.

%%%
%%% Cut a chart that bends, for example an L shaped strip, where it starts
%%% to bend. Only long and narrow charts are tested. The faces are put in
%%% levels by their distance from one end.
%%% The centre of each level, in the unfolded chart, makes a path. The cut
%%% goes between the levels where that path turns the most, on the
%%% straight side of the turn.
%%%

bend_parts(_, _, _, #sg{bend=Angle}) when Angle =< 0.0 ->
    [];
bend_parts(Fs, _, _, #sg{minf=MinFaces}) when length(Fs) < 2*MinFaces ->
    [];
bend_parts(Fs, Idx, Uv, #sg{bend=Angle,minf=MinFaces}=Sg) ->
    Set = maps:from_keys(Fs, true),
    Far = fun(Dist) ->
              {_,F} = lists:max([{D,F0} || F0 := D <- Dist]),
              F
          end,
    Dist = distances([Far(distances([hd(Fs)], Set, Sg))], Set, Sg),
    Levels = lists:foldl(fun({F,D}, Acc) ->
                             maps:update_with(D, fun(L) -> [F|L] end, [F], Acc)
                         end, #{}, maps:to_list(Dist)),
    Last = maps:size(Levels) - 1,
    Window = max(2, Last div ?BEND_WINDOW),
    Ribbon = (Last+1)*(Last+1) >= ?RIBBON_RATIO*length(Fs),
    case Ribbon andalso Last >= 5*Window andalso fill_ratio(Idx, Uv) < ?FILL_MAX of
        false ->
            [];
        true ->
            Centres = list_to_tuple([level_centre(maps:get(K, Levels), Idx, Uv)
                                     || K <- lists:seq(0, Last)]),
            Ks = lists:seq(2*Window, Last-2*Window),
            Turns = [{turn(K, Window, Centres),K} || K <- Ks],
            {Max,At} = lists:max(Turns),
            case Max >= radians(Angle) of
                false ->
                    [];
                true ->
                    Cut = bend_start(At, Max, Window, Last, Centres),
                    bend_split(Cut, Fs, Dist, Sg, MinFaces)
            end
    end.

%% Area of the unfolded chart over the area of its box (along the main axis).
fill_ratio(Idx, Uv) ->
    Polys = maps:values(Idx),
    Pts = lists:usort(lists:append(Polys)),
    Uvs = [array:get(I, Uv) || I <- Pts],
    N = length(Uvs),
    {Mx,My} = {lists:sum([X || {X,_} <- Uvs])/N,lists:sum([Y || {_,Y} <- Uvs])/N},
    Sxx = lists:sum([(X-Mx)*(X-Mx) || {X,_} <- Uvs]),
    Syy = lists:sum([(Y-My)*(Y-My) || {_,Y} <- Uvs]),
    Sxy = lists:sum([(X-Mx)*(Y-My) || {X,Y} <- Uvs]),
    Theta = 0.5*math:atan2(2.0*Sxy, Sxx-Syy),
    {C,S} = {math:cos(Theta),math:sin(Theta)},
    Rot = [{(X-Mx)*C+(Y-My)*S,-(X-Mx)*S+(Y-My)*C} || {X,Y} <- Uvs],
    {Us,Vs} = lists:unzip(Rot),
    Box = (lists:max(Us)-lists:min(Us)) * (lists:max(Vs)-lists:min(Vs)),
    PolyPts = [[array:get(I, Uv) || I <- Poly] || Poly <- Polys],
    Area = lists:sum([poly_area(Pg) || Pg <- PolyPts]),
    case Box > ?TINY of
        true -> Area / Box;
        false -> 1.0
    end.

poly_area(Pts) ->
    Next = tl(Pts) ++ [hd(Pts)],
    Cross = [X0*Y1-X1*Y0 || {{X0,Y0},{X1,Y1}} <- lists:zip(Pts, Next)],
    abs(lists:sum(Cross)) / 2.0.

level_centre(Fs, Idx, Uv) ->
    Pts = [array:get(I, Uv) || F <- Fs, I <- maps:get(F, Idx)],
    N = length(Pts),
    {lists:sum([X || {X,_} <- Pts])/N,lists:sum([Y || {_,Y} <- Pts])/N}.

%% turn(Level, Window, Centres) -> Angle in radians
turn(K, W, Centres) ->
    {X0,Y0} = element(K-W+1, Centres),
    {X1,Y1} = element(K+1, Centres),
    {X2,Y2} = element(K+W+1, Centres),
    {Ax,Ay} = {X1-X0,Y1-Y0},
    {Bx,By} = {X2-X1,Y2-Y1},
    La = math:sqrt(Ax*Ax+Ay*Ay),
    Lb = math:sqrt(Bx*Bx+By*By),
    case La > ?EPSILON andalso Lb > ?EPSILON of
        true ->
            Cos = (Ax*Bx+Ay*By) / (La*Lb),
            math:acos(max(-1.0, min(1.0, Cos)));
        false ->
            0.0
    end.

%% The cut is after the returned level. It is placed where the bend starts,
%% on the side where the path is straighter.
bend_start(At, Max, W, Last, Centres) ->
    Lo = 2*W,
    Hi = Last - 2*W,
    Sum = fun(From, To) when From =< To ->
              lists:sum([turn(K, W, Centres) || K <- lists:seq(From, To)]);
             (_, _) ->
              0.0
          end,
    Before = Sum(Lo, At-1) / max(1, At-Lo),
    After = Sum(At+1, Hi) / max(1, Hi-At),
    Limit = ?BEND_START*Max,
    case Before =< After of
        true ->
            Start = walk_bend(At, -1, Lo, Limit, W, Centres),
            max(Start-1, 0);
        false ->
            walk_bend(At, 1, Hi, Limit, W, Centres)
    end.

walk_bend(K, Step, Stop, Limit, W, Centres) when K =/= Stop ->
    Next = K + Step,
    case turn(Next, W, Centres) >= Limit of
        true -> walk_bend(Next, Step, Stop, Limit, W, Centres);
        false -> K
    end;
walk_bend(K, _, _, _, _, _) ->
    K.

bend_split(Cut, Fs, Dist, Sg, MinFaces) ->
    {Near,Far} = lists:partition(fun(F) -> maps:get(F, Dist) =< Cut end, Fs),
    case length(Near) >= MinFaces andalso length(Far) >= MinFaces of
        true ->
            Parts = lists:append([connected(P, Sg) || P <- [Near,Far]]),
            case lists:all(fun(P) -> length(P) >= MinFaces end, Parts) of
                true -> Parts;
                false -> []
            end;
        false ->
            []
    end.

%% The parts of Fs that are connected.
connected([], _) ->
    [];
connected([F|_]=Fs, Sg) ->
    Set = maps:from_keys(Fs, true),
    Reached = distances([F], Set, Sg),
    {In,Out} = lists:partition(fun(G) -> maps:is_key(G, Reached) end, Fs),
    [In|connected(Out, Sg)].

%% Two halves: every face goes to the nearest of two far apart faces.
bisect(Fs, Sg) ->
    Set = maps:from_keys(Fs, true),
    Far = fun(Dist) ->
              {_,F} = lists:max([{D,F0} || F0 := D <- Dist]),
              F
          end,
    A = Far(distances([hd(Fs)], Set, Sg)),
    Da = distances([A], Set, Sg),
    Db = distances([Far(Da)], Set, Sg),
    Unreached = 1 bsl 40,
    Near = fun(F) -> maps:get(F, Da, Unreached) =< maps:get(F, Db, Unreached) end,
    {P1,P2} = lists:partition(Near, Fs),
    [P || P <- [P1,P2], P =/= []].

distances(Front, Set, Sg) ->
    distances(Front, 0, Set, Sg, maps:from_keys(Front, 0)).

distances([], _, _, _, Dist) ->
    Dist;
distances(Front, D, Set, Sg, Dist0) ->
    Next = lists:usort([G || F <- Front, {G,_,_,_} <- neighbors(F, Sg),
                             maps:is_key(G, Set), not maps:is_key(G, Dist0)]),
    Dist = lists:foldl(fun(G, M) -> M#{G => D+1} end, Dist0, Next),
    distances(Next, D+1, Set, Sg, Dist).

%%%
%%% Join neighbouring regions again when the faces of both can be unfolded
%%% together inside the limits. Smallest regions first.
%%%

join_regions(Regions, Sg, Delta, Limit, We) ->
    Parts = #{N => Fs || {N,Fs} <- lists:enumerate(0, Regions)},
    Lab = #{F => Id || Id := Fs <- Parts, F <- Fs},
    join_loop(Parts, Lab, #{}, Sg, Delta, Limit, We).

join_loop(Parts, Lab, Tried, Sg, Delta, Limit, We) ->
    Order = lists:sort([{length(Fs),Id} || Id := Fs <- Parts]),
    case try_join(Order, Parts, Lab, Tried, Sg, Delta, Limit, We) of
        {joined,Parts1,Lab1,Tried1} ->
            join_loop(Parts1, Lab1, Tried1, Sg, Delta, Limit, We);
        none ->
            maps:values(Parts)
    end.

try_join([{Size,Id}|Order], Parts, Lab, Tried0, Sg, Delta, Limit, We) ->
    Fs = maps:get(Id, Parts),
    Counts = shared_edges(Fs, Id, Lab, Sg),
    Ranked = lists:reverse(lists:sort([{N,J} || J := N <- Counts])),
    Cands = [J || {_,J} <- Ranked],
    case try_candidates(Cands, Id, Size, Parts, Lab, Tried0, Sg, Delta,
                        Limit, We) of
        {joined,_,_,_}=Joined ->
            Joined;
        {none,Tried} ->
            try_join(Order, Parts, Lab, Tried, Sg, Delta, Limit, We)
    end;
try_join([], _, _, _, _, _, _, _) ->
    none.

try_candidates([J|Js], Id, Size, Parts, Lab, Tried, Sg, Delta, Limit, We) ->
    Other = maps:get(J, Parts),
    OtherSize = length(Other),
    Key = {min(Id, J),max(Id, J),Size,OtherSize},
    Both = Limit > 0 andalso (Size > Limit) andalso (OtherSize > Limit),
    TooBig = Size+OtherSize > ?JOIN_MAX_FACES,
    case maps:is_key(Key, Tried) orelse TooBig orelse Both of
        true ->
            try_candidates(Js, Id, Size, Parts, Lab, Tried, Sg, Delta,
                           Limit, We);
        false ->
            Union = lists:sort(maps:get(Id, Parts) ++ Other),
            case fits(Union, Sg, Delta, We) of
                true ->
                    Lab1 = maps:merge(Lab, maps:from_keys(Other, Id)),
                    Parts1 = maps:remove(J, Parts#{Id := Union}),
                    {joined,Parts1,Lab1,Tried};
                false ->
                    try_candidates(Js, Id, Size, Parts, Lab, Tried#{Key => true},
                                   Sg, Delta, Limit, We)
            end
    end;
try_candidates([], _, _, _, _, Tried, _, _, _, _) ->
    {none,Tried}.

fits(Fs, Sg, Delta, We) ->
    case scale_field(Fs, Sg, Delta, We) of
        {ok,{_,Range,Aniso,false,[]},1} ->
            Range =< Delta andalso Aniso =< ?ANISOTROPY_MAX;
        _ ->
            false
    end.

shared_edges(Fs, Id, Lab, Sg) ->
    lists:foldl(fun(F, Acc0) ->
                    lists:foldl(fun({G,_,_,_}, Acc) ->
                                    case maps:get(G, Lab) of
                                        Id -> Acc;
                                        J -> count_up(J, Acc)
                                    end
                                end, Acc0, neighbors(F, Sg))
                end, #{}, Fs).

seams(Regions, Sg) ->
    {Lab,_} =
        lists:foldl(fun(Fs, {Map,N}) ->
                        {lists:foldl(fun(F, M) -> M#{F => N} end, Map, Fs),N+1}
                    end, {#{},0}, Regions),
    Fv = Sg#sg.fv,
    maps:fold(fun(F, _, Acc0) ->
                  lists:foldl(fun({G,_,_,E}, Acc) when F < G ->
                                  case maps:get(F, Lab) =/= maps:get(G, Lab) of
                                      true -> [E|Acc];
                                      false -> Acc
                                  end;
                                 (_, Acc) ->
                                  Acc
                              end, Acc0, neighbors(F, Sg))
              end, [], Fv).

%%%
%%% Unfold the faces with LSCM and measure the scale of every face.
%%% scale_field(Faces, Sg, Delta, We) ->
%%%     {ok,{Field,Range,Aniso,Overlap,Bend},Chi} | none
%%  Bend is [] or the parts the chart is cut into at its bend, which is only
%%  searched when the chart is within the limits.
%%%  Field is #{Face => {LogScale,Area}} with the log of the mean scale
%%%  removed. Range is the width of the central 98% (by area) of the log
%%%  scale, Aniso the 95th percentile of the singular value ratio.
%%%

scale_field(Fs, Sg, Delta, We) ->
    {Vs,Idx,Tris,Bnd,Chi} = sheet(Fs, Sg, We),
    case pinned(Bnd, Vs) of
        none ->
            none;
        {Pins,PinPos} ->
            Pts = array:to_list(Vs),
            case libigl:lscm(Pts, Tris, Pins, PinPos) of
                UVs when is_list(UVs) ->
                    Uv = array:from_list(UVs),
                    {Field,Range,Aniso} = face_scales(Fs, Idx, Vs, Uv),
                    Overlap = self_overlap(border_edges(Idx), Uv),
                    Fine = not Overlap andalso Range =< Delta andalso
                           Aniso =< ?ANISOTROPY_MAX,
                    Bend = case Fine of
                               true -> bend_parts(Fs, Idx, Uv, Sg);
                               false -> []
                           end,
                    {ok,{Field,Range,Aniso,Overlap,Bend},Chi};
                _ ->
                    none
            end
    end.

%% sheet(Faces, Sg, We) -> {Vs,Idx,Tris,Boundary,Chi}
%%  The faces cut open along the cut edges. Vs is an array of positions,
%%  Idx #{Face => [Index]}, Boundary the sheet vertices on its border and
%%  Chi its Euler characteristic.
sheet(Fs, Sg, We) ->
    #sg{fv=Fv} = Sg,
    FsSet = maps:from_keys(Fs, true),
    P0 = lists:foldl(fun(F, Acc) ->
                         lists:foldl(fun(V, A) ->
                                         K = {F,V},
                                         A#{K => K}
                                     end, Acc, maps:get(F, Fv))
                     end, #{}, Fs),
    Join =
        fun(F, P1) ->
            lists:foldl(fun({G,Va,Vb,_}, P2) when F < G ->
                            case maps:is_key(G, FsSet) of
                                true ->
                                    P3 = uf_union({F,Va}, {G,Va}, P2),
                                    uf_union({F,Vb}, {G,Vb}, P3);
                                false ->
                                    P2
                            end;
                           (_, P2) ->
                            P2
                        end, P1, neighbors(F, Sg))
        end,
    P = lists:foldl(Join, P0, Fs),
    Vp = We#we.vp,
    {Vs,Idx,_,_} =
        lists:foldl(fun(F, Acc) ->
                        sheet_face(F, maps:get(F, Fv), Vp, Acc)
                    end, {array:new(),#{},#{},P}, Fs),
    Tris = lists:append([fan(I) || I <- maps:values(Idx)]),
    {Bnd,NumEdges} = boundary(Idx),
    Chi = array:size(Vs) - NumEdges + length(Fs),
    {Vs,Idx,Tris,Bnd,Chi}.

sheet_face(F, Vs, Vp, {Pos0,Idx0,Roots0,P0}) ->
    {Is,Pos,Roots,P} =
        lists:foldl(fun(V, {Acc,A0,R0,P1}) ->
                        {Root,P2} = uf_find({F,V}, P1),
                        case R0 of
                            #{Root := I} ->
                                {[I|Acc],A0,R0,P2};
                            #{} ->
                                I = array:size(A0),
                                A = array:set(I, array:get(V, Vp), A0),
                                {[I|Acc],A,R0#{Root => I},P2}
                        end
                    end, {[],Pos0,Roots0,P0}, Vs),
    {Pos,Idx0#{F => lists:reverse(Is)},Roots,P}.

fan([A,B,C|T]) ->
    fan(A, [B,C|T]);
fan(_) ->
    [].

fan(A, [B,C|T]) ->
    [[A,B,C]|fan(A, [C|T])];
fan(_, _) ->
    [].

boundary(Polys) ->
    Count = edge_counts(Polys),
    Vs = maps:fold(fun({A,B}, 1, Acc) -> [A,B|Acc];
                      (_, _, Acc) -> Acc
                   end, [], Count),
    {lists:usort(Vs),map_size(Count)}.

edge_counts(Polys) ->
    lists:foldl(fun([First|_]=Poly, Acc) ->
                    edge_count(Poly, First, Acc)
                end, #{}, maps:values(Polys)).

border_edges(Idx) ->
    Count = edge_counts(Idx),
    [E || E := 1 <- Count].

%% Does the unfolded border cross itself? The unfolding of a disk without
%% flipped triangles overlaps itself exactly when its border does.
self_overlap(Edges, _) when length(Edges) < 4 ->
    false;
self_overlap(Edges, Uv) ->
    Segs = [{A,B,array:get(A, Uv),array:get(B, Uv)} || {A,B} <- Edges],
    Lens = [e3d_vec:dist(seg_point(P), seg_point(Q)) || {_,_,P,Q} <- Segs],
    Len = lists:sum(Lens),
    Cell = max(2.0*Len/length(Segs), ?TINY),
    Grid =
        lists:foldl(fun(Seg, Acc) ->
                        grid_add(Seg, Cell, Acc)
                    end, #{}, Segs),
    lists:any(fun any_cross/1, maps:values(Grid)).

seg_point({X,Y}) -> {X,Y,0.0}.

grid_add({_,_,{Ax,Ay},{Bx,By}}=Seg, Cell, Grid) ->
    I0 = floor(min(Ax, Bx)/Cell),
    I1 = floor(max(Ax, Bx)/Cell),
    J0 = floor(min(Ay, By)/Cell),
    J1 = floor(max(Ay, By)/Cell),
    Keys = [{I,J} || I <- lists:seq(I0, I1), J <- lists:seq(J0, J1)],
    lists:foldl(fun(K, Acc) ->
                    maps:update_with(K, fun(L) -> [Seg|L] end, [Seg], Acc)
                end, Grid, Keys).

any_cross([S|Ss]) ->
    lists:any(fun(T) -> cross(S, T) end, Ss) orelse any_cross(Ss);
any_cross([]) ->
    false.

cross({A,B,P,Q}, {C,D,R,T}) ->
    case A =:= C orelse A =:= D orelse B =:= C orelse B =:= D of
        true ->
            false;
        false ->
            O1 = orient(P, Q, R),
            O2 = orient(P, Q, T),
            O3 = orient(R, T, P),
            O4 = orient(R, T, Q),
            (O1*O2 < 0.0) andalso (O3*O4 < 0.0)
    end.

orient({Ax,Ay}, {Bx,By}, {Cx,Cy}) ->
    (Bx-Ax)*(Cy-Ay) - (By-Ay)*(Cx-Ax).

edge_count([A,B|T], First, Acc) ->
    edge_count([B|T], First, count_up({min(A, B),max(A, B)}, Acc));
edge_count([Last], First, Acc) ->
    count_up({min(Last, First),max(Last, First)}, Acc).

%% Two far apart boundary vertices.
pinned(Bnd, _) when length(Bnd) < 2 ->
    none;
pinned([B|_]=Bnd, Vs) ->
    Pos = fun(I) -> array:get(I, Vs) end,
    Far = fun(From) ->
              Dists = [{e3d_vec:dist_sqr(Pos(From), Pos(I)),I} || I <- Bnd],
              {_,V} = lists:max(Dists),
              V
          end,
    V1 = Far(B),
    V0 = Far(V1),
    Len = e3d_vec:dist(Pos(V0), Pos(V1)),
    case Len > ?EPSILON of
        true ->
            {[V0,V1],[{0.0,0.0},{Len,0.0}]};
        false ->
            none
    end.

face_scales(Fs, Idx, Vs, Uv) ->
    Raw = [face_scale(F, maps:get(F, Idx), Vs, Uv) || F <- Fs],
    Area = lists:sum([A || {_,{_,A,_}} <- Raw]),
    Mean = lists:sum([L*A || {_,{L,A,_}} <- Raw]) / max(Area, ?TINY),
    Field = #{F => {L-Mean,A} || {F,{L,A,_}} <- Raw},
    Ans = lists:sort([{An,A} || {_,{_,A,An}} <- Raw]),
    Aniso = area_quantile(Ans, ?ANISOTROPY_Q*Area, 0.0),
    {Field,log_range(Raw, Area, Mean),Aniso}.

%% Width of the log scale of the faces, without the extremes.
log_range(Raw, Area, Mean) ->
    Sorted = lists:sort([{L-Mean,A} || {_,{L,A,_}} <- Raw]),
    Lo = area_quantile(Sorted, ?RANGE_LOW*Area, 0.0),
    Hi = area_quantile(Sorted, (1.0-?RANGE_LOW)*Area, 0.0),
    Hi-Lo.

area_quantile([{L,A}|T], Target, Cum0) ->
    Cum = Cum0 + A,
    case Cum >= Target of
        true -> L;
        false when T =:= [] -> L;
        false -> area_quantile(T, Target, Cum)
    end.

%% face_scale(Face, Indices, Vs, Uv) -> {Face,{LogScale,Area,Anisotropy}}
face_scale(F, Is, Vs, Uv) ->
    Tris = fan(Is),
    {Sa,Sl,Sn} =
        lists:foldl(fun([I,J,K], {Ta,Tl,Tn}=Acc) ->
                        P = {array:get(I, Vs),array:get(J, Vs),array:get(K, Vs)},
                        U = {array:get(I, Uv),array:get(J, Uv),array:get(K, Uv)},
                        case tri_scale(P, U) of
                            none ->
                                Acc;
                            {Area,Log,An} ->
                                {Ta+Area,Tl+Area*Log,Tn+Area*An}
                        end
                    end, {0.0,0.0,0.0}, Tris),
    case Sa > ?TINY of
        true ->
            {F,{Sl/Sa,Sa,Sn/Sa}};
        false ->
            {F,{0.0,?TINY,1.0}}
    end.

%% tri_scale({P0,P1,P2}, {U0,U1,U2}) -> {Area,LogScale,Anisotropy} | none
%%  Singular values of the map from the triangle to its unfolded shape.
tri_scale({P0,P1,P2}, {{U0x,U0y},{U1x,U1y},{U2x,U2y}}) ->
    E1 = e3d_vec:sub(P1, P0),
    E2 = e3d_vec:sub(P2, P0),
    L1 = e3d_vec:len(E1),
    N = e3d_vec:cross(E1, E2),
    Nn = e3d_vec:len(N),
    case L1 > ?EPSILON andalso Nn > ?EPSILON*?EPSILON of
        false ->
            none;
        true ->
            Ex = e3d_vec:divide(E1, L1),
            Ey = e3d_vec:cross(e3d_vec:divide(N, Nn), Ex),
            Bx = e3d_vec:dot(E2, Ex),
            By = e3d_vec:dot(E2, Ey),
            J00 = (U1x-U0x) / L1,
            J10 = (U1y-U0y) / L1,
            J01 = (U2x-U0x - J00*Bx) / By,
            J11 = (U2y-U0y - J10*Bx) / By,
            A = J00*J00 + J10*J10,
            C = J01*J01 + J11*J11,
            B = J00*J01 + J10*J11,
            Tr = A + C,
            Dt = math:sqrt((A-C)*(A-C) + 4.0*B*B),
            S1 = max((Tr+Dt)/2.0, ?TINY),
            S2 = max((Tr-Dt)/2.0, ?TINY),
            {Nn/2.0,0.25*(math:log(S1)+math:log(S2)),math:sqrt(S1/S2)}
    end.

%%%
%%% Group the faces by scale: bands of the same scale are joined with the
%%% neighbours of closest scale while the scale range stays inside Delta.
%%% Regions with fewer than MinFaces may exceed Delta a little (?SMALL_SLACK).
%%%

partition(Fs, Field, Sg, Delta, MinFaces) ->
    FsSet = maps:from_keys(Fs, true),
    Width = Delta / 2.0,
    Cl = Sg#sg.cl,
    Bin = fun(F) ->
              {L,_} = maps:get(F, Field),
              {floor(L/Width),maps:get(F, Cl, 0)}
          end,
    Lab = band_components(Fs, Bin, FsSet, Sg),
    Regs0 = region_table(Fs, Lab, Field, Cl),
    Nbr0 = region_neighbors(Fs, Lab, FsSet, Sg),
    Heap = lists:foldl(fun(I, H) ->
                           pair_heap(I, maps:get(I, Nbr0), Regs0, Delta, H)
                       end, gb_sets:empty(), maps:keys(Nbr0)),
    {Regs,_} = merge_regions(Heap, Regs0, Nbr0, Delta, MinFaces),
    Parts = [lists:append(R#reg.faces) || R <- maps:values(Regs)],
    fill_holes(Parts, Sg).

%%%
%%% A region that surrounds other regions is not a disk. The enclosed
%%% regions (those not reaching the border of the chart) are joined to it.
%%%

fill_holes([_]=Parts, _) ->
    Parts;
fill_holes(Parts, Sg) ->
    Faces = #{N => Fs || {N,Fs} <- lists:enumerate(0, Parts)},
    Lab = #{F => Id || Id := Fs <- Faces, F <- Fs},
    Adj0 = maps:map(fun(_, _) -> #{} end, Faces),
    {Adj,Touch} =
        maps:fold(fun(F, Id, Acc) ->
                      region_links(F, Id, Lab, Sg, Acc)
                  end, {Adj0,#{}}, Lab),
    fill_holes(Faces, Adj, Touch).

region_links(F, Id, Lab, #sg{fv=Fv}=Sg, {Adj0,Touch0}) ->
    Nbs = [N || {G,_,_,_}=N <- neighbors(F, Sg), maps:is_key(G, Lab)],
    Touch = case length(Nbs) < length(maps:get(F, Fv)) of
                true -> Touch0#{Id => true};
                false -> Touch0
            end,
    Adj = lists:foldl(fun({G,_,_,_}, Acc) ->
                          case maps:get(G, Lab) of
                              Id ->
                                  Acc;
                              Other ->
                                  Acc#{Id => (maps:get(Id, Acc))#{Other => true}}
                          end
                      end, Adj0, Nbs),
    {Adj,Touch}.

fill_holes(Faces, Adj, Touch) ->
    case find_hole(maps:keys(Adj), Adj, Touch) of
        none ->
            maps:values(Faces);
        {Id,Hole} ->
            Joined = lists:append([maps:get(H, Faces) || H <- [Id|Hole]]),
            Out = maps:without(Hole, maps:get(Id, Adj)),
            Around = lists:foldl(fun(H, Acc) ->
                                     maps:merge(Acc, maps:get(H, Adj))
                                 end, Out, Hole),
            Gone = [Id|Hole],
            Nbrs = maps:keys(maps:without(Gone, Around)),
            Adj1 = lists:foldl(fun(K, Acc) ->
                                   Set = maps:without(Hole, maps:get(K, Acc)),
                                   Acc#{K := Set#{Id => true}}
                               end, maps:without(Hole, Adj), Nbrs),
            Adj2 = Adj1#{Id := maps:from_keys(Nbrs, true)},
            fill_holes((maps:without(Hole, Faces))#{Id := Joined}, Adj2, Touch)
    end.

%% find_hole(Ids, Adj, Touch) -> {Id,[Enclosed]} | none
find_hole([Id|Ids], Adj, Touch) ->
    Rest = maps:remove(Id, Adj),
    Comps = components(maps:keys(Rest), Id, Adj, #{}, []),
    Hole = [C || C <- Comps, not lists:any(fun(X) -> maps:is_key(X, Touch) end, C)],
    case Hole of
        [] -> find_hole(Ids, Adj, Touch);
        [_|_] -> {Id,lists:append(Hole)}
    end;
find_hole([], _, _) ->
    none.

components([X|Xs], Skip, Adj, Seen, Acc) ->
    case Seen of
        #{X := _} ->
            components(Xs, Skip, Adj, Seen, Acc);
        #{} ->
            {Comp,Seen1} = reach([X], Skip, Adj, Seen#{X => true}, [X]),
            components(Xs, Skip, Adj, Seen1, [Comp|Acc])
    end;
components([], _, _, _, Acc) ->
    Acc.

reach([X|Todo], Skip, Adj, Seen, Comp) ->
    New = [Y || Y <- maps:keys(maps:get(X, Adj)), Y =/= Skip,
                not maps:is_key(Y, Seen)],
    Seen1 = lists:foldl(fun(Y, S) -> S#{Y => true} end, Seen, New),
    reach(New++Todo, Skip, Adj, Seen1, New++Comp);
reach([], _, _, Seen, Comp) ->
    {Comp,Seen}.

band_components(Fs, Bin, FsSet, Sg) ->
    {Lab,_} =
        lists:foldl(fun(F, {Map,N}) ->
                        case Map of
                            #{F := _} ->
                                {Map,N};
                            #{} ->
                                {flood([F], Bin(F), N, Map, Bin, FsSet, Sg),N+1}
                        end
                    end, {#{},0}, Fs),
    Lab.

flood([F|Todo], B, R, Map0, Bin, FsSet, Sg) ->
    Map = Map0#{F => R},
    New = [G || {G,_,_,_} <- neighbors(F, Sg),
                maps:is_key(G, FsSet), not maps:is_key(G, Map),
                Bin(G) =:= B],
    New1 = lists:usort(New),
    flood(New1++Todo, B, R, Map, Bin, FsSet, Sg);
flood([], _, _, Map, _, _, _) ->
    Map.

region_table(Fs, Lab, Field, Cl) ->
    lists:foldl(fun(F, Acc) ->
                    {L,A} = maps:get(F, Field),
                    R = maps:get(F, Lab),
                    case Acc of
                        #{R := #reg{faces=[Mem],n=N,area=Ar,wsum=W,
                                    lo=Lo,hi=Hi}=Reg} ->
                            Acc#{R => Reg#reg{faces=[[F|Mem]],n=N+1,area=Ar+A,
                                              wsum=W+A*L,lo=min(Lo, L),
                                              hi=max(Hi, L)}};
                        #{} ->
                            Acc#{R => #reg{faces=[[F]],n=1,area=A,wsum=A*L,
                                           lo=L,hi=L,cl=maps:get(F, Cl, 0),ver=0}}
                    end
                end, #{}, Fs).

region_neighbors(Fs, Lab, FsSet, Sg) ->
    lists:foldl(fun(F, Acc0) ->
                    R = maps:get(F, Lab),
                    lists:foldl(fun({G,_,_,_}, Acc) ->
                                    In = maps:is_key(G, FsSet),
                                    region_edge(In, R, G, Lab, Acc)
                                end, Acc0, neighbors(F, Sg))
                end, #{}, Fs).

region_edge(true, R, G, Lab, Acc) ->
    case maps:get(G, Lab) of
        R ->
            Acc;
        Other ->
            Set = maps:get(R, Acc, #{}),
            Acc#{R => Set#{Other => true}}
    end;
region_edge(false, _, _, _, Acc) ->
    Acc.

mean(#reg{wsum=W,area=A}) -> W / A.

%% Joining regions of the same normal cluster is preferred.
link_cost(#reg{cl=Ci}=Ri, #reg{cl=Cj}=Rj, Delta) ->
    Penalty = case Ci =:= Cj of
                  true -> 0.0;
                  false -> Delta
              end,
    abs(mean(Ri) - mean(Rj)) + Penalty.

pair_heap(I, Nbrs, Regs, Delta, Heap) ->
    lists:foldl(fun(J, H) when I < J ->
                    Ri = maps:get(I, Regs),
                    Rj = maps:get(J, Regs),
                    Cost = link_cost(Ri, Rj, Delta),
                    gb_sets:add({Cost,I,J,Ri#reg.ver,Rj#reg.ver}, H);
                   (_, H) ->
                    H
                end, Heap, maps:keys(Nbrs)).

merge_regions(Heap0, Regs, Nbr, Delta, MinFaces) ->
    case gb_sets:is_empty(Heap0) of
        true ->
            {Regs,Nbr};
        false ->
            {{_,I,J,Vi,Vj},Heap} = gb_sets:take_smallest(Heap0),
            case Regs of
                #{I := #reg{ver=Vi}=Ri,J := #reg{ver=Vj}=Rj} ->
                    Small = min(Ri#reg.n, Rj#reg.n) < MinFaces,
                    Range = max(Ri#reg.hi, Rj#reg.hi) - min(Ri#reg.lo, Rj#reg.lo),
                    Slack = Small andalso (Range =< ?SMALL_SLACK*Delta),
                    case (Range =< Delta) orelse Slack of
                        true ->
                            join_regions(I, J, Heap, Regs, Nbr, Delta, MinFaces);
                        false ->
                            merge_regions(Heap, Regs, Nbr, Delta, MinFaces)
                    end;
                #{} ->
                    merge_regions(Heap, Regs, Nbr, Delta, MinFaces)
            end
    end.

join_regions(I, J, Heap0, Regs0, Nbr0, Delta, MinFaces) ->
    #{I := Ri,J := Rj} = Regs0,
    Rn = Ri#reg{faces=Rj#reg.faces++Ri#reg.faces,
                n=Ri#reg.n+Rj#reg.n,
                area=Ri#reg.area+Rj#reg.area,
                wsum=Ri#reg.wsum+Rj#reg.wsum,
                lo=min(Ri#reg.lo, Rj#reg.lo),
                hi=max(Ri#reg.hi, Rj#reg.hi),
                cl=case Ri#reg.n >= Rj#reg.n of
                       true -> Ri#reg.cl;
                       false -> Rj#reg.cl
                   end,
                ver=Ri#reg.ver+1},
    Regs = maps:remove(J, Regs0#{I := Rn}),
    Around = maps:keys(maps:remove(I, maps:get(J, Nbr0))),
    Nbr1 = lists:foldl(fun(K, Acc) ->
                           Set = maps:remove(J, maps:get(K, Acc)),
                           Acc#{K := Set#{I => true}}
                       end, Nbr0, Around),
    NI = maps:remove(J, maps:remove(I, maps:merge(maps:get(I, Nbr1),
                                                  maps:get(J, Nbr0)))),
    Nbr = maps:remove(J, Nbr1#{I := NI}),
    Heap = lists:foldl(fun(K, H) ->
                           Rk = maps:get(K, Regs),
                           Cost = link_cost(Rn, Rk, Delta),
                           {A,B,Va,Vb} = pair_order(I, Rn#reg.ver, K, Rk#reg.ver),
                           gb_sets:add({Cost,A,B,Va,Vb}, H)
                       end, Heap0, maps:keys(NI)),
    merge_regions(Heap, Regs, Nbr, Delta, MinFaces).

pair_order(I, Vi, K, Vk) when I < K -> {I,K,Vi,Vk};
pair_order(I, Vi, K, Vk) -> {K,I,Vk,Vi}.

inner_edge(E, Etab) ->
    #edge{vs=Va,ve=Vb,lf=Lf,rf=Rf} = array:get(E, Etab),
    {E,{Va,Vb,Lf,Rf}}.

boundary_counts(Es, Etab) ->
    lists:foldl(fun(E, Acc0) ->
                    #edge{vs=Va,ve=Vb} = array:get(E, Etab),
                    Acc = count_up(Va, Acc0),
                    count_up(Vb, Acc)
                end, #{}, Es).

count_up(V, Map) ->
    maps:update_with(V, fun(N) -> N+1 end, 1, Map).

edge_vertices(Es, Ed) ->
    Vs = lists:foldl(fun(E, Acc) ->
                         {Va,Vb,_,_} = maps:get(E, Ed),
                         [Va,Vb|Acc]
                     end, [], Es),
    maps:from_keys(Vs, true).

%%%
%%% Angle defect, cones and edge costs.
%%%

angle_sums(Faces, We) ->
    Vp = We#we.vp,
    lists:foldl(fun(F, Acc) ->
                    [V1,V2|_] = Vs = wings_face:vertices_ccw(F, We),
                    corners(Vs ++ [V1,V2], Vp, Acc)
                end, #{}, Faces).

corners([P,C,N|T], Vp, Acc0) ->
    Angle = corner_angle(array:get(P, Vp), array:get(C, Vp), array:get(N, Vp)),
    Acc = maps:update_with(C, fun(A) -> A+Angle end, Angle, Acc0),
    corners([C,N|T], Vp, Acc);
corners(_, _, Acc) -> Acc.

corner_angle(Pp, Pc, Pn) ->
    A = e3d_vec:sub(Pp, Pc),
    B = e3d_vec:sub(Pn, Pc),
    Den = e3d_vec:len(A) * e3d_vec:len(B),
    case Den > 1.0e-20 of
        true ->
            Cos = e3d_vec:dot(A, B) / Den,
            math:acos(max(-1.0, min(1.0, Cos)));
        false ->
            0.0
    end.

free_defects(Sums, Fixed) ->
    #{V => ?TWO_PI-S || V := S <- Sums, not maps:is_key(V, Fixed)}.

%% The median defect is the noise level of the chart.
cone_threshold(Theta, _) when Theta > 0.0 ->
    radians(Theta);
cone_threshold(_, Defect) ->
    Floor = radians(?THETA_FLOOR),
    Ceil = radians(?THETA_CEIL),
    Vals = lists:sort([abs(D) || D <- maps:values(Defect)]),
    Len = length(Vals),
    case Len of
        0 ->
            Floor;
        _ ->
            Median = lists:nth(Len div 2 + 1, Vals),
            min(Ceil, max(Floor, ?THETA_FACTOR*Median))
    end.

cones(Theta, Sharp, Defect, Ed, Normals) ->
    Big = [V || V := D <- Defect, abs(D) > Theta],
    Cones = maps:from_keys(Big, true),
    case Sharp > 0.0 of
        true -> maps:merge(Cones, crease_cones(Sharp, Defect, Ed, Normals));
        false -> Cones
    end.

%% Curvature spread along a chain of sharp edges counts as cones. A chain is
%% one dimensional, so a smooth surface never forms such a group.
crease_cones(Sharp, Defect, Ed, Normals) ->
    CosC = math:cos(radians(Sharp)),
    SharpEs = [{Va,Vb} || _ := {Va,Vb,F1,F2} <- Ed,
                          e3d_vec:dot(maps:get(F1, Normals),
                                      maps:get(F2, Normals)) < CosC],
    {Parent,Deg} =
        lists:foldl(fun({Va,Vb}, {P,D0}) ->
                        D = count_up(Vb, count_up(Va, D0)),
                        {uf_union(Va, Vb, P),D}
                    end, {#{},#{}}, SharpEs),
    {Groups,_} =
        lists:foldl(fun(V, {G,P0}) ->
                        {R,P} = uf_find(V, P0),
                        {maps:update_with(R, fun(L) -> [V|L] end, [V], G),P}
                    end, {#{},Parent}, maps:keys(Deg)),
    Rims = [rim_members(Vs, Deg, Defect) || Vs <- maps:values(Groups)],
    maps:from_keys(lists:append(Rims), true).

rim_members(Vs, Deg, Defect) ->
    Low = radians(?CREASE_LOW),
    Total = radians(?CREASE_TOTAL),
    SumDeg = lists:sum([maps:get(V, Deg) || V <- Vs]),
    Members = [V || V <- Vs, abs_defect(V, Defect) >= Low],
    SumDefect = lists:sum([abs_defect(V, Defect) || V <- Members]),
    NumVs = length(Vs),
    MeanDeg = SumDeg / max(NumVs, 1),
    Rim = MeanDeg =< ?CREASE_MAX_MEAN_DEGREE andalso
        length(Members) >= ?CREASE_MIN_VERTS andalso SumDefect >= Total,
    case Rim of
        true -> Members;
        false -> []
    end.

abs_defect(V, Defect) ->
    abs(maps:get(V, Defect, 0.0)).

edge_costs(Ed, Normals, Vp, Weight) ->
    maps:map(fun(_, {Va,Vb,F1,F2}) ->
                 Len = e3d_vec:dist(array:get(Va, Vp), array:get(Vb, Vp)),
                 Dot = e3d_vec:dot(maps:get(F1, Normals), maps:get(F2, Normals)),
                 Sharp = (1.0-Dot) / 2.0,
                 Len * (1.0-Weight*Sharp) + 1.0e-12
             end, Ed).

%% Edges already cut can not be crossed.
adjacency(Ed, Cost, Pre) ->
    maps:fold(fun(E, {Va,Vb,_,_}, Acc0) ->
                  case maps:is_key(E, Pre) of
                      true ->
                          Acc0;
                      false ->
                          C = maps:get(E, Cost),
                          Acc = add_adj(Va, {Vb,E,C}, Acc0),
                          add_adj(Vb, {Va,E,C}, Acc)
                  end
              end, #{}, Ed).

add_adj(V, Item, Adj) ->
    maps:update_with(V, fun(L) -> [Item|L] end, [Item], Adj).

%%%
%%% Stage 1: connect the cones.
%%%

%% A closed chart has nothing to attach the cuts to: they are rooted at the
%% strongest cone (or vertex). A closed chart with a handle and no cones is
%% opened by the tree-cotree stage alone.
roots(Cones, Src, _, _) when Src =/= [] ->
    {Cones,Src};
roots(Cones, [], Chi0, _) when map_size(Cones) =:= 0, Chi0 < 2 ->
    {Cones,[]};
roots(Cones0, [], Chi0, #chart{defect=Defect,adj=Adj}) ->
    Cand =
        case map_size(Cones0) of
            0 -> maps:keys(Defect);
            _ -> maps:keys(Cones0)
        end,
    {_,Root} = lists:max([{abs_defect(V, Defect),V} || V <- Cand]),
    Cones1 =
        case map_size(Cones0) < 2 andalso Chi0 >= 2 of
            true ->
                {Dist,_} = dijkstra([Root], Adj),
                {_,Far} = lists:max([{D,V} || V := D <- Dist]),
                Cones0#{Far => true};
            false ->
                Cones0
        end,
    {Cones1#{Root => true},[Root]}.

%% connect_cones(Cones, Sources, Adj) -> {[Edge],Sources}
%%  Repeatedly joins the cone nearest to the cut graph with a shortest path.
connect_cones(Cones, Src0, Adj) ->
    Remaining = maps:without(Src0, Cones),
    SrcMap = maps:from_keys(Src0, true),
    Q = add_sources(Src0, empty),
    Dist = maps:from_keys(Src0, 0.0),
    connect_cones(Remaining, SrcMap, Adj, Q, Dist, #{}, []).

connect_cones(Remaining, Src, Adj, Q0, Dist0, Pred0, Tree) ->
    case nearest_cone(Q0, Adj, Remaining, Dist0, Pred0) of
        none ->
            {Tree,Src};
        {Cone,Q1,Dist,Pred} ->
            {Vs,Es} = trace_path(Cone, Pred, Src, [], []),
            NewSrc = maps:merge(Src, maps:from_keys(Vs, true)),
            Dist1 = maps:merge(Dist, maps:from_keys(Vs, 0.0)),
            Q = add_sources(Vs, Q1),
            connect_cones(maps:without(Vs, Remaining), NewSrc, Adj,
                          Q, Dist1, Pred, Es ++ Tree)
    end.

trace_path(V, Pred, Src, Vs, Es) ->
    case maps:is_key(V, Src) of
        true ->
            {Vs,Es};
        false ->
            {U,E} = maps:get(V, Pred),
            trace_path(U, Pred, Src, [V|Vs], [E|Es])
    end.

%%%
%%% Shortest paths from a set of sources.
%%%

%% dijkstra(Sources, Adj) -> {Dist,Pred}
dijkstra(Sources, Adj) ->
    Dist = maps:from_keys(Sources, 0.0),
    dijkstra_loop(add_sources(Sources, empty), Adj, Dist, #{}).

add_sources([S|Ss], Q) ->
    add_sources(Ss, heap_add({0.0,S}, Q));
add_sources([], Q) ->
    Q.

dijkstra_loop(empty, _, Dist, Pred) ->
    {Dist,Pred};
dijkstra_loop(Q0, Adj, Dist, Pred) ->
    {{D,U},Q1} = heap_pop(Q0),
    case maps:get(U, Dist) of
        Du when D > Du ->
            dijkstra_loop(Q1, Adj, Dist, Pred);
        _ ->
            Edges = maps:get(U, Adj, []),
            {Q,Dist1,Pred1} = relax(Edges, D, U, Q1, Dist, Pred),
            dijkstra_loop(Q, Adj, Dist1, Pred1)
    end.

%% nearest_cone(Queue, Adj, Cones, Dist, Pred) -> none | {Cone,Queue,Dist,Pred}
%%  Continues a search until it reaches the nearest of the cones.
nearest_cone(empty, _, _, _, _) ->
    none;
nearest_cone(_, _, Cones, _, _) when map_size(Cones) =:= 0 ->
    none;
nearest_cone(Q0, Adj, Cones, Dist, Pred) ->
    {{D,U},Q1} = heap_pop(Q0),
    case maps:get(U, Dist) of
        Du when D > Du ->
            nearest_cone(Q1, Adj, Cones, Dist, Pred);
        _ when is_map_key(U, Cones) ->
            {U,Q1,Dist,Pred};
        _ ->
            Edges = maps:get(U, Adj, []),
            {Q,Dist1,Pred1} = relax(Edges, D, U, Q1, Dist, Pred),
            nearest_cone(Q, Adj, Cones, Dist1, Pred1)
    end.

relax([{V,E,C}|T], D, U, Q, Dist, Pred) ->
    Nd = D + C,
    case Dist of
        #{V := Dv} when Nd >= Dv ->
            relax(T, D, U, Q, Dist, Pred);
        #{} ->
            relax(T, D, U, heap_add({Nd,V}, Q), Dist#{V => Nd}, Pred#{V => {U,E}})
    end;
relax([], _, _, Q, Dist, Pred) ->
    {Q,Dist,Pred}.

%% Priority queue: a pairing heap, `empty` or {Smallest,[Heap]}.
heap_add(Item, Heap) ->
    heap_merge({Item,[]}, Heap).

heap_pop({Item,Subs}) ->
    {Item,heap_pairs(Subs)}.

heap_merge(Heap, empty) ->
    Heap;
heap_merge({A,SubsA}=HeapA, {B,SubsB}=HeapB) ->
    case A =< B of
        true -> {A,[HeapB|SubsA]};
        false -> {B,[HeapA|SubsB]}
    end.

heap_pairs([]) ->
    empty;
heap_pairs([Heap]) ->
    Heap;
heap_pairs([HeapA,HeapB|Rest]) ->
    heap_merge(heap_merge(HeapA, HeapB), heap_pairs(Rest)).

%%%
%%% Stage 2: tree-cotree.
%%%

%% cotree_graph(Chart, CutSet, Sources) -> #{Edge => true}
%%  The cuts, plus every inner edge that a spanning tree of the faces (not
%%  crossing the cuts) does not cross. The tree prefers the expensive edges,
%%  and avoids a shortest path forest so the cuts stay short.
cotree_graph(#chart{faces=Faces,ed=Ed,cost=Cost,adj=Adj,defect=Defect},
             CutSet, Src) ->
    Roots =
        case map_size(Src) of
            0 ->
                Abs = [{abs_defect(V0, Defect),V0} || V0 <- maps:keys(Defect)],
                {_,V} = lists:max(Abs),
                [V];
            _ ->
                maps:keys(Src)
        end,
    {_,Pred} = dijkstra(Roots, Adj),
    Forest = #{E => true || {_,E} <- maps:values(Pred)},
    Dual = lists:sort([{-maps:get(E, Cost),E,Lf,Rf} ||
                          E := {_,_,Lf,Rf} <- Ed]),
    NFaces = length(Faces),
    {Tree0,Connected} = dual_spanning(Dual, maps:merge(CutSet, Forest), NFaces),
    Tree =
        case Connected of
            true ->
                Tree0;
            false ->
                {Tree1,_} = dual_spanning(Dual, CutSet, NFaces),
                Tree1
        end,
    Extra = [E || E <- maps:keys(Ed), not maps:is_key(E, CutSet),
                  not maps:is_key(E, Tree)],
    maps:merge(CutSet, maps:from_keys(Extra, true)).

dual_spanning(Dual, Blocked, NFaces) ->
    {Es,_} =
        lists:foldl(fun({_,E,Lf,Rf}, {Acc,P0}) ->
                        span_edge(maps:is_key(E, Blocked), E, Lf, Rf, Acc, P0)
                    end, {[],#{}}, Dual),
    {maps:from_keys(Es, true),NFaces - length(Es) =:= 1}.

span_edge(true, _, _, _, Acc, P) ->
    {Acc,P};
span_edge(false, E, Lf, Rf, Acc, P0) ->
    {R1,P1} = uf_find(Lf, P0),
    {R2,P2} = uf_find(Rf, P1),
    case R1 =:= R2 of
        true -> {Acc,P2};
        false -> {[E|Acc],P2#{R1 => R2}}
    end.

%%%
%%% Remove dangling branches that do not end at a cone. The edges that were
%%% cut before are never removed.
%%%

prune_graph(Graph, Cones, #chart{ed=Ed,bd=Bd,pre=Pre}) ->
    Inc = lists:foldl(fun(E, Acc0) ->
                          {Va,Vb,_,_} = maps:get(E, Ed),
                          Acc = add_inc(Va, E, Acc0),
                          add_inc(Vb, E, Acc)
                      end, #{}, maps:keys(Graph)),
    Leaves = [V || V <- maps:keys(Inc), leaf_edge(V, Inc, Bd, Cones) =/= none],
    prune(Leaves, Graph, Inc, Bd, Cones, Pre, Ed).

add_inc(V, E, Inc) ->
    maps:update_with(V, fun(L) -> [E|L] end, [E], Inc).

leaf_edge(V, Inc, Bd, Cones) ->
    case {maps:is_key(V, Cones),maps:get(V, Inc, []),maps:get(V, Bd, 0)} of
        {false,[E],0} -> E;
        _ -> none
    end.

prune([V|Stack], Graph, Inc, Bd, Cones, Pre, Ed) ->
    case leaf_edge(V, Inc, Bd, Cones) of
        none ->
            prune(Stack, Graph, Inc, Bd, Cones, Pre, Ed);
        E ->
            case maps:is_key(E, Pre) of
                true ->
                    prune(Stack, Graph, Inc, Bd, Cones, Pre, Ed);
                false ->
                    {Va,Vb,_,_} = maps:get(E, Ed),
                    U = case Va of
                            V -> Vb;
                            _ -> Va
                        end,
                    Inc1 = Inc#{V := [],U := lists:delete(E, maps:get(U, Inc))},
                    Stack1 =
                        case leaf_edge(U, Inc1, Bd, Cones) of
                            none -> Stack;
                            _ -> [U|Stack]
                        end,
                    prune(Stack1, maps:remove(E, Graph), Inc1, Bd, Cones, Pre, Ed)
            end
    end;
prune([], Graph, _, _, _, _, _) ->
    Graph.

%%%
%%% Union-find on a map. A missing key is a root of its own set.
%%%

uf_find(X, P) ->
    case P of
        #{X := X} ->
            {X,P};
        #{X := Y} ->
            {R,P1} = uf_find(Y, P),
            {R,P1#{X := R}};
        #{} ->
            {X,P#{X => X}}
    end.

uf_union(A, B, P0) ->
    {Ra,P1} = uf_find(A, P0),
    {Rb,P2} = uf_find(B, P1),
    P2#{Ra => Rb}.

radians(Deg) -> Deg * math:pi() / 180.0.
