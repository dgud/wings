%%
%%  wings_shapes_uv.erl --
%%
%%     Unfolds the walls of a primitive into UV islands.
%%
%%  Copyright (c) 2026 Micheus Vieira
%%
%%  See the file "license.terms" for information on usage and redistribution
%%  of this file, and for a DISCLAIMER OF ALL WARRANTIES.
%%
%%     $Id$
%%

-module(wings_shapes_uv).
-export([create_uv_dlg/0,layout/3,unfold/2,azimuthal/2,island/2,pack/2,fan/2,
         lengths/4,cum/2,ring_len/3,split_strip/3,cap_radius/2,cap_face/3,cross_scale/1,cross/4]).
-export_type([face/0, island/0, grid_pos/0, cum/0]).

-include("wings.hrl").

%% A face as a list of vertex indexes (0-based).
-type face() :: [non_neg_integer()].
%% Cumulative distances of the levels, see lengths/4; read with cum/2.
-type cum() :: tuple().
%% Faces with their UVs, and the width and height of the island.
-type island() :: {[face()], [[wings_va:uv_coords()]], float(), float()}.
%% Pos(K, N): the position of the grid point of column K and level N.
-type grid_pos() :: fun((integer(), integer()) -> e3d_vec:point()).
%% Cell(V): the {Column, Level} of the vertex V.
-type grid_cell() :: fun((non_neg_integer()) -> {integer(), integer()}).
%% The vertex positions, indexed by vertex index + 1.
-type vtab() :: tuple().
-type cross_side() :: front | left | right | back | top | bottom.

%%%
%%% The walls of a primitive are a grid of M columns around a closed loop (K)
%%% and L levels (N), the levels being a closed loop too when Closed is true.
%%% Pos(K, N) gives the position of a grid point and Cell(V) gives the {K, N}
%%% of a vertex index. The walls are unfolded into strips keeping the real
%%% lengths, the flat parts of the walls and the caps are projected on the XZ
%%% plane and placed above them, all with the same scale.
%%%
%%% The other exported functions are shared by the primitives that have their
%%% own layout: lengths/4 measures a grid for a proportional strip,
%%% cap_radius/2 and cap_face/3 draw a cap as a regular polygon with the area
%%% of the real one, and cross_scale/1 and cross/4 unfold a box like an opened
%%% box (a cross with the front in the middle); unfold/2 unfolds a mesh of
%%% flat faces into islands; azimuthal/2 projects a patch of a sphere around
%%% its center; island/2 and pack/2 move the islands of a layout
%%% of their own to the origin and place them side by side in 0..1, and fan/2
%%% unfolds the triangles around an apex as a sector.
%%% create_uv_dlg/0 is the dialog item that lets the user choose whether the
%%% UV coordinates are created.
%%%

-spec create_uv_dlg() -> {string(), boolean(), [{key, create_uv}]}.
create_uv_dlg() ->
    {?__(1,"Create UV coordinates"),wings_pref:get_value(primitive_uv, true),[{key,create_uv}]}.

-spec layout({Pos::grid_pos(), M::pos_integer(), L::pos_integer(),
              Closed::boolean(), Cell::grid_cell(), Walls::[face()]},
             Caps::[face()], vtab()) ->
          {CapFs::[wings_we_build:face()], WallFs::[wings_we_build:face()]}.
layout({Pos, M, L, Closed, Cell, Walls}, Caps, Vt) ->
    Parts = parts(Pos, M, L, Closed, Cell, Walls),
    Strips = [strip(Part, M) || {strip, Part} <- Parts],
    Flats = [project([F], Vt) || F <- Caps] ++ [project(Fs, Vt) || {flat, Fs} <- Parts],
    StripH = lists:sum([H || {_,_,_,H} <- Strips]),
    StripW = lists:max([0.0 | [W || {_,_,W,_} <- Strips]]),
    FlatW = lists:sum([W || {_,_,W,_} <- Flats]),
    FlatH = lists:max([0.0 | [H || {_,_,_,H} <- Flats]]),
    Big = lists:max([StripW, StripH, FlatW, FlatH]),
    Gap = 0.02 * Big,
    NStrips = length(Strips),
    NFlats = length(Flats),
    TotW = max(StripW, FlatW + Gap*NFlats),
    TotH = StripH + Gap*NStrips + FlatH,
    Scale = 1.0 / max(max(TotW, TotH), ?EPSILON),
    {StripUvs, Y0} =
        lists:mapfoldl(fun({Fs, Uvs, _, H}, Y) ->
                           {place(Fs, Uvs, 0.0, Y, Scale), Y+H+Gap}
                       end, 0.0, Strips),
    {FlatUvs, _} =
        lists:mapfoldl(fun({Fs, Uvs, W, _}, X) ->
                           {place(Fs, Uvs, X, Y0, Scale), X+W+Gap}
                       end, 0.0, Flats),
    Map = #{F => Uv || Part <- StripUvs ++ FlatUvs, {F, Uv} <- Part},
    Face = fun(F) -> {default,F,maps:get(F, Map),none,none} end,
    {[Face(F) || F <- Caps], [Face(F) || F <- Walls]}.

place(Fs, Uvs, X, Y, Scale) ->
    [{F, [{(X+U)*Scale, (Y+V)*Scale} || {U,V} <- Uv]} || {F,Uv} <- lists:zip(Fs, Uvs)].

%% The wall is split at its flat segments (a segment is the strip between two
%% levels): the flat ones are projected and each run of the others is a strip.
parts(Pos, M, L, Closed, Cell, Walls) ->
    Flat = [flat(Pos, M, N, (N+1) rem L) || N <- lists:seq(0, L-1)],
    Mixed = lists:member(true, Flat) andalso lists:member(false, Flat),
    case Closed andalso Mixed of
        true -> split(Pos, L, Cell, Walls, list_to_tuple(Flat));
        false -> [{strip, {Pos, L, Cell, Walls}}]
    end.

flat(Pos, M, N0, N1) ->
    Dys = [abs(element(2, Pos(I, N0)) - element(2, Pos(I, N1))) || I <- lists:seq(0, M-1)],
    lists:max(Dys) < ?EPSILON.

split(Pos, L, Cell, Walls, Types) ->
    Type = fun(N) -> element(N+1, Types) end,
    [S0|_] = [N || N <- lists:seq(0, L-1), Type(N) =/= Type((N-1+L) rem L)],
    Order = [(S0+J) rem L || J <- lists:seq(0, L-1)],
    Tagged = [{index(F, Cell, L, 2), F} || F <- Walls],
    [part(Run, Pos, L, Cell, Tagged) || Run <- runs([{Type(N), N} || N <- Order])].

part({Flat, Segs}, Pos, L, Cell, Tagged) ->
    Fs = [F || {S,F} <- Tagged, lists:member(S, Segs)],
    case Flat of
        true ->
            {flat, Fs};
        false ->
            A = hd(Segs),
            Pos1 = fun(I, N) -> Pos(I, (N+A) rem L) end,
            Cell1 =
                fun(V) ->
                    {K, N} = Cell(V),
                    {K, (N-A+L) rem L}
                end,
            {strip, {Pos1, length(Segs)+1, Cell1, Fs}}
    end.

%% Groups the consecutive elements with the same key.
runs([]) -> [];
runs([{Key,X}|Rest]) ->
    {Same, Others} = lists:splitwith(fun({K,_}) -> K =:= Key end, Rest),
    [{Key, [X | [Y || {_,Y} <- Same]]} | runs(Others)].

%% The column (Which = 1) or the segment (Which = 2) of a face, the one at the
%% seam being the last.
index(F, Cell, Max, Which) ->
    Is = lists:usort([element(Which, Cell(V)) || V <- F]),
    case Is of
        [0,Last] when Last =:= Max-1, Max > 2 -> Last;
        [First|_] -> First
    end.

%% A strip of two levels is unfolded face by face, the others have a band of
%% vertical segments with the faces of the rest hanging from it.
strip({Pos, 2, Cell, Fs}, M) ->
    chain(Pos, M, Cell, Fs);
strip({Pos, L, Cell, Fs}, M) ->
    flaps(Pos, M, L, Cell, Fs, wall_band(Pos, M, L)).

chain(Pos, M, Cell, Fs) ->
    H0 = e3d_vec:dist(Pos(0, 0), Pos(0, 1)),
    Cols = list_to_tuple(cols(0, M, Pos, {{0.0,H0}, {0.0,0.0}})),
    Pt = fun(K, N) -> element(N+1, element(K+1, Cols)) end,
    island(Fs, [wall(F, Cell, M, Pt) || F <- Fs]).

cols(M, M, _, Col) -> [Col];
cols(K, M, Pos, {A2,D2}=Col) ->
    Quad = {Pos(K,1), Pos(K,0), Pos(K+1,0), Pos(K+1,1)},
    {B2, C2} = attach(Quad, {D2,A2}, -1.0),
    [Col | cols(K+1, M, Pos, {B2,C2})].

%% The band is the run of segments between rings with the same length (the
%% vertical wall), or the first segment when there is none.
wall_band(Pos, M, L) ->
    Tots = [ring_len(Pos, M, N) || N <- lists:seq(0, L-1)],
    Same = [abs(T0 - T1) < ?EPSILON || {T0, T1} <- lists:zip(lists:droplast(Tots), tl(Tots))],
    Runs = runs(lists:zip(Same, lists:seq(0, L-2))),
    Bands = [Segs || {true, Segs} <- Runs],
    case Bands of
        [] -> {0, 0};
        [Segs|_] -> {hd(Segs), lists:last(Segs)}
    end.

%% The faces of the bevel are unfolded from the band, column by column, so they
%% are not connected to each other. The columns whose bevel gets wider than the
%% wall would overlap their neighbors, so each of them is cut as an island of
%% its own and the islands are placed side by side with a gap between them.
flaps(Pos, M, L, Cell, Fs, {A, B}) ->
    Tagged = [{index(F, Cell, L, 2), F} || F <- Fs],
    BandFs = [F || {S,F} <- Tagged, S >= A, S =< B],
    FlapFs = [F || {S,F} <- Tagged, (S < A) orelse (S > B)],
    Pt = band_points(Pos, M, A, B),
    Cols = list_to_tuple([col(Pos, K, Pt, {A, B, L}) || K <- lists:seq(0, M-1)]),
    Items = [{index(F, Cell, M, 1), F, wall(F, Cell, M, Pt)} || F <- BandFs] ++
        [{index(F, Cell, M, 1), F, flap_face(F, Cell, M, Cols)} || F <- FlapFs],
    Groups = runs([{group(Pos, K, {A, B, L}), K} || K <- lists:seq(0, M-1)]),
    ChkIsland =
        fun(Ks) ->
            IslFs = [F || {C,F,_} <- Items, lists:member(C, Ks)],
            IslUvs = [Uv || {C,_,Uv} <- Items, lists:member(C, Ks)],
            island(IslFs, IslUvs)
        end,
    Islands = [ChkIsland(Ks) || {_, Ks} <- Groups],
    H = lists:max([Hi || {_,_,_,Hi} <- Islands]),
    Gap = 0.1 * H,
    {Placed, W} =
        lists:mapfoldl(fun({Fs1, Uvs, Wi, _}, X) ->
                           {{Fs1, [[{U+X,V} || {U,V} <- Uv] || Uv <- Uvs]}, X+Wi+Gap}
                       end, 0.0, Islands),
    {lists:append([Fs1 || {Fs1,_} <- Placed]), lists:append([Uvs || {_,Uvs} <- Placed]), W-Gap, H}.

band_points(Pos, M, A, B) ->
    Rings = list_to_tuple([ring(Pos, M, N) || N <- lists:seq(A, B+1)]),
    Dvs = [avg_dist(Pos, M, N, N+1) || N <- lists:seq(A, B)],
    {VStarts, H} =
        lists:mapfoldl(fun(D, Acc) ->
                           {Acc, Acc+D}
                       end, 0.0, Dvs),
    CumV = list_to_tuple(VStarts ++ [H]),
    fun(K, N) ->
        {element(K+1, element(N-A+1, Rings)), element(N-A+1, CumV)}
    end.

%% A column whose bevel is wider at some level than at the wall is a group of
%% its own, the other ones are grouped in runs.
group(Pos, K, {A, B, L}) ->
    Len = fun(N) -> e3d_vec:dist(Pos(K, N), Pos(K+1, N)) end,
    Wall = Len(A),
    Levels = lists:seq(0, A-1) ++ lists:seq(B+2, L-1),
    Widen = lists:any(fun(N) -> Len(N) > Wall + ?EPSILON end, Levels),
    case Widen of
        true -> {widen, K};
        false -> wall
    end.

%% The points of the two sides of the column K for the levels above and below
%% the band, keyed by {Side, Level}.
col(Pos, K, Pt, {A, B, L}) ->
    Top = flap(Pos, {Pt(K,A), Pt(K+1,A)}, {K, -1.0}, A, lists:seq(A-1, 0, -1)),
    Bot = flap(Pos, {Pt(K,B+1), Pt(K+1,B+1)}, {K, 1.0}, B+1, lists:seq(B+2, L-1)),
    maps:from_list(Top ++ Bot).

flap(Pos, {P2,Q2}, {K,Hand}, Base, Levels) ->
    Start = [{{0,Base}, P2}, {{1,Base}, Q2}],
    {Pts, _} =
        lists:foldl(fun(N, {Acc, {Pp,Qp,Np}}) ->
                        Quad = {Pos(K,Np), Pos(K+1,Np), Pos(K+1,N), Pos(K,N)},
                        {R2, S2} = attach(Quad, {Pp,Qp}, Hand),
                        {[{{1,N}, R2}, {{0,N}, S2} | Acc], {S2,R2,N}}
                    end, {Start, {P2,Q2,Base}}, Levels),
    Pts.

flap_face(F, Cell, M, Cols) ->
    Col = index(F, Cell, M, 1),
    Map = element(Col+1, Cols),
    [maps:get({side(K, Col), N}, Map) || V <- F, {K,N} <- [Cell(V)]].

side(Col, Col) -> 0;
side(_, _) -> 1.

%% Unfolds the quad {P,Q,R,S} with P and Q already placed in the plane at
%% {P2,Q2}, as two triangles. Hand is 1.0 when the quad turns counterclockwise
%% and -1.0 when it turns clockwise.
attach({P,Q,R,S}, {P2,Q2}, Hand) ->
    R2 = tri(P2, Q2, e3d_vec:dist(P, R), e3d_vec:dist(Q, R), Hand),
    S2 = tri(P2, R2, e3d_vec:dist(P, S), e3d_vec:dist(R, S), Hand),
    {R2, S2}.

tri({Px,Py}, {Qx,Qy}, RP, RQ, Side) ->
    Dx = Qx - Px,
    Dy = Qy - Py,
    L = math:sqrt(Dx*Dx + Dy*Dy),
    case L < ?EPSILON of
        true ->
            {Px, Py};
        false ->
            Ex = Dx / L,
            Ey = Dy / L,
            X = (RP*RP - RQ*RQ + L*L) / (2*L),
            Y = math:sqrt(max(RP*RP - X*X, 0.0)),
            {Px + Ex*X - Ey*Y*Side, Py + Ey*X + Ex*Y*Side}
    end.

project(Fs, Vt) ->
    island(Fs, [[{X,-Z} || V <- F, {X,_,Z} <- [element(V+1, Vt)]] || F <- Fs]).

%% pack(Fs, Islands) -> [{default,F,UVs,none,none}]
%%  Places the islands {Fs,Uvs,W,H} in rows, the tallest first, choosing the
%%  width of the rows that gives the squarest result, scaled to fit in 0..1,
%%  and returns the faces Fs with their UVs.
-spec pack([face()], [island(), ...]) ->
          [{default, face(), [wings_va:uv_coords()], none, none}].
pack(Fs, Islands0) ->
    Islands = lists:reverse(lists:keysort(4, Islands0)),
    Ws = [W || {_,_,W,_} <- Islands],
    Hs = [H || {_,_,_,H} <- Islands],
    Gap = 0.02 * max(lists:max(Ws), lists:max(Hs)),
    {Widths, _} =
        lists:mapfoldl(fun(W, Acc) ->
                           {Acc + W, Acc + W + Gap}
                       end, 0.0, Ws),
    Layouts = [shelves(Islands, Wt, Gap) || Wt <- Widths],
    {Size, Placed} = lists:min(Layouts),
    Scale = 1.0 / max(Size, ?EPSILON),
    Pairs = [place(Fs1, Uvs, X, Y, Scale) || {{Fs1, Uvs, _, _}, X, Y} <- Placed],
    Map = #{F => Uv || Part <- Pairs, {F, Uv} <- Part},
    [{default,F,maps:get(F, Map),none,none} || F <- Fs].

%% The islands in rows of at most the width Wt: {Size, [{Island,X,Y}]}, where
%% Size is the larger side of the result.
shelves(Islands, Wt, Gap) ->
    Put =
        fun({_,_,W,H}=Isl, {X, Y, RowH, Acc}) ->
            case (X > 0.0) andalso (X + W > Wt + ?EPSILON) of
                true -> {W + Gap, Y + RowH + Gap, H, [{Isl, 0.0, Y + RowH + Gap} | Acc]};
                false -> {X + W + Gap, Y, max(RowH, H), [{Isl, X, Y} | Acc]}
            end
        end,
    {_, Y, RowH, Placed} = lists:foldl(Put, {0.0, 0.0, 0.0, []}, Islands),
    Width = lists:max([X + W || {{_,_,W,_}, X, _} <- Placed]),
    {max(Width, Y + RowH), Placed}.

%% fan(Apex, Ps) -> [[A2,P2,Q2]]
%%  Unfolds the triangles {Apex,P,Q} of the consecutive points of the closed
%%  loop Ps side by side, as the sector of a cone.
-spec fan(Apex::e3d_vec:point(), Loop::[e3d_vec:point(), ...]) -> [[wings_va:uv_coords()]].
fan(Apex, [P0|_]=Ps) ->
    A2 = {0.0, 0.0},
    Start = {e3d_vec:dist(Apex, P0), 0.0},
    Pairs = lists:zip(Ps, tl(Ps) ++ [P0]),
    {Tris, _} =
        lists:mapfoldl(fun({P, Q}, P2) ->
                           Q2 = tri(A2, P2, e3d_vec:dist(Apex, Q), e3d_vec:dist(P, Q), 1.0),
                           {[A2, P2, Q2], Q2}
                       end, Start, Pairs),
    Tris.

%% unfold(Fs, Vt) -> [{Fs1,Uvs1,W,H}]
%%  Unfolds a mesh of flat faces into islands. The coplanar faces are grouped
%%  as one piece; each piece is attached to a placed neighbor through a
%%  common edge, breadth first from the first piece, and a piece that would
%%  overlap the island is left for another neighbor or for a new island.
-spec unfold([face()], vtab()) -> [island()].
unfold(Fs, Vt) ->
    FsT = list_to_tuple(Fs),
    PieceList0 = pieces(lists:enumerate(Fs), FsT, Vt),
    PieceList = lists:enumerate(PieceList0),
    Pieces = list_to_tuple(PieceList0),
    Edges = edge_map(PieceList, FsT),
    Ctx = {Pieces, FsT, Vt, Edges},
    unfold_islands([J || {J, _} <- PieceList], Ctx, []).

unfold_islands([], _, Acc) ->
    lists:reverse(Acc);
unfold_islands([Root|Rest], {Pieces, FsT, Vt, _}=Ctx, Acc) ->
    {_, [P,Q|_]=Hull} = element(Root, Pieces),
    Anchor = {{P, Q}, {{0.0,0.0}, {e3d_vec:dist(P, Q), 0.0}}},
    {P3, P2} = Anchor,
    Placed = unfold_bfs([Root], #{Root => Anchor}, [place_face(Hull, P3, P2)], Ctx),
    Ids = lists:sort(maps:keys(Placed)),
    Members = [{F, maps:get(Id, Placed)} || Id <- Ids, F <- element(1, element(Id, Pieces))],
    Uvs = [place_face(face_points(element(F, FsT), Vt), FP3, FP2) || {F, {FP3, FP2}} <- Members],
    Island = island([element(F, FsT) || {F, _} <- Members], Uvs),
    unfold_islands(Rest -- Ids, Ctx, [Island|Acc]).

%% The placed pieces are kept with the anchor of their placement: two of
%% their points and the positions of these in the plane. Hulls are the
%% outlines in the plane of all placed pieces; a piece is checked against
%% all of them, including the ones placed in the same step.
unfold_bfs([], Placed, _, _) ->
    Placed;
unfold_bfs([I|Queue], Placed0, Hulls0, {Pieces, FsT, Vt, Edges}=Ctx) ->
    {Members, _} = element(I, Pieces),
    {P3, P2} = maps:get(I, Placed0),
    Outline = fun(J) -> {_, Hull} = element(J, Pieces), Hull end,
    Attach =
        fun({A, B, A2, B2}, {Placed, Hulls, New}=Acc) ->
            case neighbor(A, B, Edges, Placed) of
                none ->
                    Acc;
                J ->
                    PA = element(A+1, Vt),
                    PB = element(B+1, Vt),
                    Hull2 = place_face(Outline(J), {PB, PA}, {B2, A2}),
                    case overlaps(Hull2, Hulls) of
                        true -> Acc;
                        false -> {Placed#{J => {{PB, PA}, {B2, A2}}}, [Hull2|Hulls], [J|New]}
                    end
            end
        end,
    EdgeList = [E || F <- Members, E <- face_edges(element(F, FsT), Vt, P3, P2)],
    {Placed1, Hulls1, New} = lists:foldl(Attach, {Placed0, Hulls0, []}, EdgeList),
    unfold_bfs(Queue ++ lists:reverse(New), Placed1, Hulls1, Ctx).

face_edges(F, Vt, P3, P2) ->
    F2 = place_face(face_points(F, Vt), P3, P2),
    Corners = lists:zip(F, F2),
    [{A, B, A2, B2} || {{A,A2},{B,B2}} <- lists:zip(Corners, tl(Corners) ++ [hd(Corners)])].

face_points(F, Vt) ->
    [element(V+1, Vt) || V <- F].

%% The pieces of coplanar faces: {Members, Hull}, the members as indexes in
%% FsT and the hull as the points of their convex outline. IFs are the
%% faces numbered from 1.
pieces(IFs, FsT, Vt) ->
    Key =
        fun(F) ->
            Ps = face_points(F, Vt),
            N = e3d_vec:normal(Ps),
            D = e3d_vec:dot(N, hd(Ps)),
            {round_key(N), round(D*1.0e4)}
        end,
    Groups = lists:foldl(fun({I, F}, Map) ->
                             K = Key(F),
                             Map#{K => [I | maps:get(K, Map, [])]}
                         end, #{}, IFs),
    [{lists:reverse(Is), hull(Is, FsT, Vt)} || {_, Is} <- lists:sort(maps:to_list(Groups))].

round_key({X,Y,Z}) ->
    {round(X*1.0e4), round(Y*1.0e4), round(Z*1.0e4)}.

%% The convex outline of the faces Is, which are coplanar, as 3D points in
%% counterclockwise order seen from outside.
hull([I|_]=Is, FsT, Vt) ->
    [P0,P1|_] = Ps0 = face_points(element(I, FsT), Vt),
    Ex = e3d_vec:norm_sub(P1, P0),
    Ey = e3d_vec:cross(e3d_vec:normal(Ps0), Ex),
    Ps = lists:usort(lists:append([face_points(element(J, FsT), Vt) || J <- Is])),
    Flat = lists:sort([{e3d_vec:dot(e3d_vec:sub(P, P0), Ex),
                        e3d_vec:dot(e3d_vec:sub(P, P0), Ey), P}
                       || P <- Ps]),
    Lower = chain(Flat, []),
    Upper = chain(lists:reverse(Flat), []),
    [P || {_,_,P} <- tl(Lower) ++ tl(Upper)].

%% Andrew's monotone chain: the points sorted, keeping only left turns.
chain([], Acc) ->
    lists:reverse(Acc);
chain([P|Rest], [B,A|Acc0]=Acc) ->
    case turn(A, B, P) =< 0.0 of
        true -> chain([P|Rest], [A|Acc0]);
        false -> chain(Rest, [P|Acc])
    end;
chain([P|Rest], Acc) ->
    chain(Rest, [P|Acc]).

turn({Ax,Ay,_}, {Bx,By,_}, {Px,Py,_}) ->
    (Bx-Ax)*(Py-Ay) - (By-Ay)*(Px-Ax).

%% PieceList is [{J, {Members, Hull}}]; returns the pieces of each edge.
edge_map(PieceList, FsT) ->
    Add =
        fun({J, {Members, _}}, Map0) ->
            lists:foldl(fun(I, Map) ->
                            F = element(I, FsT),
                            lists:foldl(fun({A, B}, M) ->
                                            Key = {min(A, B), max(A, B)},
                                            M#{Key => [J | maps:get(Key, M, [])]}
                                        end, Map, lists:zip(F, tl(F) ++ [hd(F)]))
                        end, Map0, Members)
        end,
    lists:foldl(Add, #{}, PieceList).

neighbor(A, B, Edges, Placed) ->
    Others = [J || J <- maps:get({min(A, B), max(A, B)}, Edges, []),
                   not maps:is_key(J, Placed)],
    case Others of
        [J|_] -> J;
        [] -> none
    end.

%% Places the flat face with the points Ps in the plane, with its points P and
%% Q at P2 and Q2 and the face to the left of P2->Q2.
place_face(Ps, {P, Q}, {{Px,Py}=P2, {Qx,Qy}}) ->
    Ex = e3d_vec:norm_sub(Q, P),
    Ey = e3d_vec:cross(e3d_vec:normal(Ps), Ex),
    Len = e3d_vec:dist(P, Q),
    Dx = (Qx-Px) / Len,
    Dy = (Qy-Py) / Len,
    [uv_point(e3d_vec:sub(Pt, P), {Ex, Ey}, P2, {Dx, Dy}) || Pt <- Ps].

uv_point(D, {Ex, Ey}, {Px, Py}, {Dx, Dy}) ->
    X = e3d_vec:dot(D, Ex),
    Y = e3d_vec:dot(D, Ey),
    {Px + X*Dx - Y*Dy, Py + X*Dy + Y*Dx}.

overlaps(P, Polys) ->
    Eps = 1.0e-5 * perimeter(P),
    lists:any(fun(Q) -> not separated(P, Q, Eps) end, Polys).

%% Convex polygons are apart when one of their edge normals separates them.
separated(P, Q, Eps) ->
    Axes = axes(P) ++ axes(Q),
    lists:any(fun(Axis) ->
                  {PMin, PMax} = extent(P, Axis),
                  {QMin, QMax} = extent(Q, Axis),
                  (PMax < QMin + Eps) orelse (QMax < PMin + Eps)
              end, Axes).

axes(P) ->
    [{Y1-Y2, X2-X1} || {{X1,Y1},{X2,Y2}} <- lists:zip(P, tl(P) ++ [hd(P)])].

extent(P, {Ax, Ay}) ->
    Ds = [X*Ax + Y*Ay || {X,Y} <- P],
    {lists:min(Ds), lists:max(Ds)}.

perimeter(P) ->
    Ls = [math:sqrt((X1-X2)*(X1-X2) + (Y1-Y2)*(Y1-Y2)) || {{X1,Y1},{X2,Y2}} <- lists:zip(P, tl(P) ++ [hd(P)])],
    lists:sum(Ls).

%% azimuthal(Fs, Vt) -> {Fs,Uvs,W,H}
%%  The azimuthal equidistant projection of the faces of a patch of a sphere
%%  around the mean direction of their vertices: the distances from the
%%  center of the patch are kept and the directions around it too.
-spec azimuthal([face()], vtab()) -> island().
azimuthal(Fs, Vt) ->
    Points = fun(F) -> [element(V+1, Vt) || V <- F] end,
    Ps = lists:append([Points(F) || F <- Fs]),
    Dirs = [e3d_vec:norm(P) || P <- Ps],
    C = e3d_vec:norm(e3d_vec:add(Dirs)),
    Ls = [e3d_vec:len(P) || P <- Ps],
    LSum = lists:sum(Ls),
    R = LSum / length(Ls),
    Up = case abs(element(2, C)) > 0.9 of
             true -> {0.0,0.0,1.0};
             false -> {0.0,1.0,0.0}
         end,
    E1 = e3d_vec:norm(e3d_vec:sub(Up, e3d_vec:mul(C, e3d_vec:dot(Up, C)))),
    E2 = e3d_vec:cross(E1, C),
    Frame = {C, E1, E2, R},
    island(Fs, [[azimuthal_uv(e3d_vec:norm(P), Frame) || P <- Points(F)] || F <- Fs]).

azimuthal_uv(D, {C, E1, E2, R}) ->
    Theta = math:acos(max(-1.0, min(1.0, e3d_vec:dot(D, C)))),
    A = e3d_vec:dot(D, E2),
    B = e3d_vec:dot(D, E1),
    L = math:sqrt(A*A + B*B),
    case L < ?EPSILON of
        true -> {0.0, 0.0};
        false -> {R*Theta*A/L, R*Theta*B/L}
    end.

%% Moves the island to the origin and mirrors it when it is turned over.
-spec island([face()], [[wings_va:uv_coords()], ...]) -> island().
island(Fs, Uvs0) ->
    {{UMin,VMin}, {UMax,VMax}} = bb_2d(Uvs0),
    W = UMax - UMin,
    Uvs = [[{U-UMin, V-VMin} || {U,V} <- Uv] || Uv <- Uvs0],
    Areas = [area(Uv) || Uv <- Uvs],
    AreaSum = lists:sum(Areas),
    case AreaSum < 0 of
        true -> {Fs, [[{W-U,V} || {U,V} <- Uv] || Uv <- Uvs], W, VMax-VMin};
        false -> {Fs, Uvs, W, VMax-VMin}
    end.

%% bb_2d(Uvs) -> {{UMin,VMin}, {UMax,VMax}}
%%  The bounding box of the UV points of a list of faces.
bb_2d([[{U0,V0}|_]|_]=Uvs) ->
    Extend =
        fun({U,V}, {{UMin,VMin}, {UMax,VMax}}) ->
            {{min(U, UMin), min(V, VMin)}, {max(U, UMax), max(V, VMax)}}
        end,
    lists:foldl(fun(Uv, BB) -> lists:foldl(Extend, BB, Uv) end,
                {{U0,V0}, {U0,V0}}, Uvs).

%% lengths(Pos, M, L, Closed) -> {Cum, RingLen}
%%  Cum is a tuple with the cumulative average distance between the levels
%%  (L+1 entries when the levels are a closed loop, L when they are not) and
%%  RingLen is the average length of the rings.
-spec lengths(grid_pos(), M::pos_integer(), L::pos_integer(), Closed::boolean()) ->
          {Cum::cum(), RingLen::float()}.
lengths(Pos, M, L, Closed) ->
    NSegs = case Closed of
                true -> L;
                false -> L-1
            end,
    Dvs = [avg_dist(Pos, M, N, (N+1) rem L) || N <- lists:seq(0, NSegs-1)],
    {Starts, Total} =
        lists:mapfoldl(fun(D, Acc) ->
                           {Acc, Acc+D}
                       end, 0.0, Dvs),
    Rings = [ring_len(Pos, M, N) || N <- lists:seq(0, L-1)],
    RingSum = lists:sum(Rings),
    {list_to_tuple(Starts ++ [Total]), RingSum / L}.

%% cum(N, Cum) -> Distance
%%  The cumulative distance from the first level to the level N (0-based).
-spec cum(non_neg_integer(), cum()) -> float().
cum(N, Cum) ->
    D = element(N+1, Cum),
    true = is_float(D),
    D.

%% split_strip(Cum, RingLen, {VBase, VHeight}) -> {Rect, Scale}
%%  Lays out a tube (a grid closed around, see lengths/4) as two strips:
%%  it is cut at the level nearest the middle of its length and the two
%%  halves are stacked in the band VBase..VBase+VHeight, keeping the real
%%  proportions. Rect(I, T0, T1) gives {U0, U1, V0, V1} of the segment I
%%  between the fractions T0 and T1 (0..1) around the tube.
-spec split_strip(Cum::cum(), RingLen::float(), {float(), float()}) ->
          {Rect::fun((non_neg_integer(), float(), float()) ->
                            {float(), float(), float(), float()}),
           Scale::float()}.
split_strip(Cum, Lv, {VBase, VHeight}) ->
    NSegs = tuple_size(Cum) - 1,
    Total = cum(NSegs, Cum),
    Mid = Total / 2,
    Cuts = [{abs(cum(I, Cum) - Mid), I} || I <- lists:seq(1, NSegs-1)],
    {_, Half} = lists:min(Cuts),
    LenA = cum(Half, Cum),
    LenB = Total - LenA,
    Gap = 0.01,
    Scale = min(1.0 / max(LenA, LenB), (VHeight - Gap) / (2*Lv)),
    Rect =
        fun(I, T0, T1) ->
            {Start, Len, Base} =
                case I < Half of
                    true -> {0.0, LenA, VBase};
                    false -> {LenA, LenB, VBase + Lv*Scale + Gap}
                end,
            U0 = (Len - (cum(I, Cum) - Start)) * Scale,
            U1 = (Len - (cum(I+1, Cum) - Start)) * Scale,
            V0 = Base + T0 * Lv * Scale,
            V1 = Base + T1 * Lv * Scale,
            {U0, U1, V0, V1}
        end,
    {Rect, Scale}.

%% cap_radius(Ps, Factor) -> R
%%  The radius of the regular polygon with as many sides as Ps and Factor
%%  times the area of the planar polygon Ps.
-spec cap_radius([e3d_vec:point(), ...], Factor::float()) -> float().
cap_radius(Ps, Factor) ->
    N = length(Ps),
    Pairs = lists:zip(Ps, tl(Ps) ++ [hd(Ps)]),
    Sum =
        lists:foldl(fun({A,B}, Acc) ->
                        e3d_vec:add(Acc, e3d_vec:cross(A, B))
                    end, {0.0,0.0,0.0}, Pairs),
    Area = e3d_vec:len(Sum) / 2,
    RegArea = (N/2) * math:sin(2*math:pi()/N),
    math:sqrt(Area*Factor/RegArea).

%% cap_face(Face, Center, R) -> UvFace
%%  The face with its UVs on a regular polygon of radius R around Center.
-spec cap_face(face(), Center::wings_va:uv_coords(), R::float()) -> wings_we_build:face().
cap_face(Idx, {Cx,Cy}, R) ->
    N = length(Idx),
    Delta = math:pi()*2/N,
    UVs = [{Cx+R*math:cos(I*Delta), Cy+R*math:sin(I*Delta)} || I <- lists:seq(0, N-1)],
    {default,Idx,UVs,none,none}.

%% cross_scale(Sizes) -> Scale
%%  The scale that fits the opened-box cross of a box with the half sizes
%%  Sizes in 0..1.
-spec cross_scale({Sx::float(), Sy::float(), Sz::float()}) -> float().
cross_scale({Sx,Sy,Sz}) ->
    1.0 / max(max(4*Sz + 4*Sx, 2*Sy + 4*Sz), ?EPSILON).

%% cross(Side, Pt, Sizes, Scale) -> UV
%%  The UV of the point Pt of the unit cube (-1..1) on the side Side of the
%%  opened-box cross of a box with the half sizes Sizes.
-spec cross(cross_side(), Pt::{number(), number(), number()},
            Sizes::{float(), float(), float()}, Scale::float()) -> wings_va:uv_coords().
cross(Side, Pt, Sizes, Scale) ->
    {U, V} = cross_uv(Side, Pt, Sizes),
    {U*Scale, V*Scale}.

cross_uv(front, {X,Y,_}, {Sx,Sy,Sz}) -> {2*Sz+(X+1)*Sx, 2*Sz+(Y+1)*Sy};
cross_uv(left, {_,Y,Z}, {_,Sy,Sz}) -> {(Z+1)*Sz, 2*Sz+(Y+1)*Sy};
cross_uv(right, {_,Y,Z}, {Sx,Sy,Sz}) -> {2*Sz+2*Sx+(1-Z)*Sz, 2*Sz+(Y+1)*Sy};
cross_uv(back, {X,Y,_}, {Sx,Sy,Sz}) -> {4*Sz+2*Sx+(1-X)*Sx, 2*Sz+(Y+1)*Sy};
cross_uv(top, {X,_,Z}, {Sx,Sy,Sz}) -> {2*Sz+(X+1)*Sx, 2*Sz+2*Sy+(1-Z)*Sz};
cross_uv(bottom, {X,_,Z}, {Sx,_,Sz}) -> {2*Sz+(X+1)*Sx, (Z+1)*Sz}.

ring(Pos, M, N) ->
    Ds = ring_dists(Pos, M, N),
    {Starts, Total} =
        lists:mapfoldl(fun(D, Acc) ->
                           {Acc, Acc+D}
                       end, 0.0, Ds),
    list_to_tuple(Starts ++ [Total]).

%% ring_len(Pos, M, N) -> Length
%%  The length of the closed ring of the level N of a grid of M columns.
-spec ring_len(grid_pos(), M::pos_integer(), N::integer()) -> float().
ring_len(Pos, M, N) ->
    lists:foldl(fun(D, Acc) -> D + Acc end, 0.0, ring_dists(Pos, M, N)).

ring_dists(Pos, M, N) ->
    [e3d_vec:dist(Pos(I, N), Pos(I+1, N)) || I <- lists:seq(0, M-1)].

avg_dist(Pos, M, N0, N1) ->
    Ds = [e3d_vec:dist(Pos(I, N0), Pos(I, N1)) || I <- lists:seq(0, M-1)],
    DSum = lists:sum(Ds),
    DSum / M.

wall(F, Cell, M, Pt) ->
    Cells = [Cell(V) || V <- F],
    Ks = [K || {K,_} <- Cells],
    Seam = lists:member(0, Ks) andalso lists:member(M-1, Ks),
    [Pt(wrap(K, M, Seam), N) || {K,N} <- Cells].

wrap(0, M, true) -> M;
wrap(K, _, _) -> K.

area(Uv) ->
    Pairs = lists:zip(Uv, tl(Uv) ++ [hd(Uv)]),
    Terms = [U1*V2 - U2*V1 || {{U1,V1},{U2,V2}} <- Pairs],
    TermSum = lists:sum(Terms),
    TermSum / 2.
