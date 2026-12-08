%%
%%  e3d_bv.erl --
%%
%%     Bounding volume operations.
%%        Bounding boxes and quickhull, and eigen-vecs calculation implemented
%%
%%  Copyright (c) 2001-2011 Dan Gudmundsson
%%
%%  See the file "license.terms" for information on usage and redistribution
%%  of this file, and for a DISCLAIMER OF ALL WARRANTIES.
%%
%%     $Id$
%%

-module(e3d_bv).

%% Bounding Box/Sphere
-export([box/0,box/1,box/2,box/3,
	 union/2, dist/2, intersect/2,
	 center/1,max_extent/1,
	 surface_area/1,volume/1,
	 sphere/1,cylinder/4,
	 inside/2, hit/2, hit/3, inv_sign/1]).

%% Other Stuff
-export([eigen_vecs/1,quickhull/1,covariance_matrix/1]).

%% 2D convex hull and minimum-area oriented bounding box
-export([convex_hull_2d/1,min_area_obb_2d/1,obb_bounds_2d/2]).
-import(e3d_vec, [dot/2,add/2,average/1,average/2,dist_sqr/2,normal/1]).
-import(lists, [foldl/3]).

-include("e3d.hrl").

-compile(inline).

-type vector() :: e3d_vec:vector().
-type point()  :: e3d_vec:point().

-define(BB_MIN, {{?E3D_INFINITY,?E3D_INFINITY,?E3D_INFINITY},
		 {-?E3D_INFINITY,-?E3D_INFINITY,-?E3D_INFINITY}}).


-doc """
Creates a bounding box.

Infinite if no arguments is given.
Enclosing the two points or list if given.
The box is expanded with Epsilon in all directions if given.

```erlang
box() -> infinite_box;
box(point, point |[Epsilon])
box([points]|[Epsilon])
```
""".

-spec box() -> e3d_bbox().
box() ->
    ?BB_MIN.

-spec box([point()]) -> e3d_bbox().
box([{X,Y,Z}|Vs]) ->
    bounding_box_1(Vs, X, X, Y, Y, Z, Z).

-spec box([point()], float()) -> e3d_bbox();
         (point(), point()) -> e3d_bbox().
box([{X,Y,Z}|Vs], Expand) ->
    {Min, Max} = bounding_box_1(Vs, X, X, Y, Y, Z, Z),
    {add(Min, {-Expand,-Expand,-Expand}), add(Max,{Expand,Expand,Expand})};

box({V10,V11,V12}, {V20,V21,V22}) ->
    {MinX, MaxX} = if V10 < V20 -> {V10,V20};
		      true      -> {V20,V10}
		   end,
    {MinY, MaxY} = if V11 < V21 -> {V11, V21};
		      true      -> {V21, V11}
		   end,
    {MinZ, MaxZ} =if V12 < V22 -> {V12, V22};
		     true      -> {V22, V12}
		  end,
    {{MinX,MinY,MinZ},{MaxX,MaxY,MaxZ}}.

-spec box(vector(), vector(), float()) -> e3d_bbox().
box({V10,V11,V12}, {V20,V21,V22}, Expand) ->

    {MinX, MaxX} = if V10 < V20 -> {V10,V20};
		      true      -> {V20,V10}
		   end,
    {MinY, MaxY} = if V11 < V21 -> {V11, V21};
		      true      -> {V21, V11}
		   end,
    {MinZ, MaxZ} =if V12 < V22 -> {V12, V22};
		     true      -> {V22, V12}
		  end,
    {add({MinX,MinY,MinZ}, {-Expand,-Expand,-Expand}),
     add({MaxX,MaxY,MaxZ}, {Expand,Expand,Expand})}.


-doc """
Distance between two BB's or false if they intersect
""".
-spec dist(e3d_bbox(), e3d_bbox()) -> false | float().
dist({{Nx1,Ny1,Nz1}, {Fx1,Fy1,Fz1}},
     {{Nx2,Ny2,Nz2}, {Fx2,Fy2,Fz2}}) ->
    DS0 = 0.0,
    DS1 = if Fx2 < Nx1 -> Xt=(Nx1-Fx2), DS0 + Xt*Xt;
	     Fx1 < Nx2 -> Xt=(Nx2-Fx1), DS0 + Xt*Xt;
	     true -> DS0
	  end,
    DS2 = if Fy2 < Ny1 -> Yt=(Ny1-Fy2), DS1 + Yt*Yt;
	     Fy1 < Ny2 -> Yt=(Ny2-Fy1), DS1 + Yt*Yt;
	     true -> DS1
	  end,
    DS3 = if Fz2 < Nz1 -> Zt=(Nz1-Fz2), DS2 + Zt*Zt;
	     Fz1 < Nz2 -> Zt=(Nz2-Fz1), DS2 + Zt*Zt;
	     true -> DS2
	  end,
    DS3 > 0.0 andalso DS3.


-doc """
Checks if two BB's intersect
""".
-spec intersect(e3d_bbox(), e3d_bbox()) -> boolean().
intersect({{Nx1,Ny1,Nz1}, {Fx1,Fy1,Fz1}},
	  {{Nx2,Ny2,Nz2}, {Fx2,Fy2,Fz2}}) ->
    if Nx1 > Fx2 orelse Nx2 > Fx1 -> false;
       Ny1 > Fy2 orelse Ny2 > Fy1 -> false;
       Nz1 > Fz2 orelse Nz2 > Fz1 -> false;
       true -> true
    end.


-doc """
Creates the union of a bounding box and point| bounding box
""".
-spec union(e3d_bbox(), vector() | e3d_bbox()) -> e3d_bbox().
union(BBox1 = {Min1={V10,V11,V12}, Max1={V20,V21,V22}},
      BBox2 = {Min2={V30,V31,V32}, Max2={V40,V41,V42}}) ->
    %%  Avoid tuple construction if unnecessary
    %%    {{erlang:min(V10,V30), erlang:min(V11,V31), erlang:min(V12,V32)},
    %%     {erlang:max(V20,V40), erlang:max(V21,V41), erlang:max(V22,V42)}};
    %% Bjorn fix the compiler :-)
    %% The compiler can not optimize away the tuple construction
    %% that's why the code looks like this.
    if V10 =< V30  ->
	    if V11 =< V31 ->
		    if V12 =< V32 ->
			    if V20 >= V40  ->
				    if V21 >= V41 ->
					    if V22 >= V42 -> BBox1;
					       true -> {Min1, {V20,V21,V42}}
					    end;
				       true -> {Min1, {V20, V41, erlang:max(V22,V42)}}
				    end;
			       true ->
				    {Min1, {V40, erlang:max(V21,V41), erlang:max(V22,V42)}}
			    end;
		       true ->
			    {{V10,V11,V32}, max_point(Max1, Max2)}
		    end;
	       true ->
		    {{V10, V31, erlang:min(V12,V32)}, max_point(Max1, Max2)}
	    end;
       true ->
	    if V31 =< V11 ->
		    if V32 =< V12 ->
			    if V40 >= V20  ->
				    if V41 >= V21 ->
					    if V42 >= V22 -> BBox2;
					       true -> {Min2, {V40,V41,V22}}
					    end;
				       true ->
					    {Min2, {V40, V21, erlang:max(V42,V22)}}
				    end;
			       true ->
				    {Min2, {V20, erlang:max(V41,V21), erlang:max(V42,V22)}}
			    end;
		       true ->
			    {{V30, V31, V12}, max_point(Max1, Max2)}
		    end;
	       true ->
		    {{V30, V11, erlang:min(V12, V32)}, max_point(Max1, Max2)}
	    end
    end;

union(BBox = {Min0={V10,V11,V12}, Max0 = {V20,V21,V22}},
      Point = {V30,V31,V32}) ->
    if V10 =< V30  ->
	    if V11 =< V31 ->
		    if V12 =< V32 ->
			    if V20 >= V30  ->
				    if V21 >= V31 ->
					    if V22 >= V32 -> BBox;
					       true -> {Min0, {V20,V21,V32}}
					    end;
				       true -> {Min0, {V20, V31, erlang:max(V22,V32)}}
				    end;
			       true ->
				    {Min0, {V30, erlang:max(V21,V31), erlang:max(V22,V32)}}
			    end;
		       true ->
			    {{V10,V11,V32}, max_point(Max0, Point)}
		    end;
	       true ->
		    {{V10, V31, erlang:min(V12,V32)}, max_point(Max0, Point)}
	    end;
       true ->
	    if V31 =< V11 ->
		    if V32 =< V12 -> {Point, max_point(Max0, Point)};
		       true -> {{V30,V31,V12}, max_point(Max0, Point)}
		    end;
	       true -> {{V30,V11,erlang:min(V12,V32)}, max_point(Max0, Point)}
	    end
    end.

-doc """
Creates a bounding sphere from a bounding box
""".

-spec sphere(e3d_bbox()) -> e3d_bsphere().
sphere(BB = {{_,_,_}, Max = {_,_,_}}) ->
    Center = center(BB),
    {Center,
     case inside(Center, BB) of
	 true  -> dist_sqr(Center, Max);
	 false -> 0.0
     end}.


-doc """
Creates a bounding cylinder
""".

-spec cylinder(point(), number(), number(), vector()) -> e3d_bcylinder().
cylinder(Center={_,_,_}, Radius, Height, Axis)
  when is_number(Height), is_number(Radius) ->
    Matrix = e3d_mat:rotate_s_to_t(Axis, {0.0,1.0,0.0}),
    Center1=e3d_mat:mul_vector(Matrix,Center),
    {Center1,Radius*Radius,Height*0.5,Matrix}.


-doc """
Returns the center of the bounding volume
""".
-spec center(e3d_bv()) -> point().
center({Min = {_,_,_}, Max = {_,_,_}}) ->
    average(Min,Max);
center({Center, DistSqr}) when is_number(DistSqr) ->
    Center.

-doc """
Returns the surface area of the bounding volume
""".
-spec surface_area(e3d_bv()) -> float().
surface_area({Min = {Minx,_,_}, Max = {MaxX,_,_}}) ->
    if Minx > MaxX -> 0.0;
       true ->
	    {X,Y,Z} = e3d_vec:sub(Max, Min),
	    (X*Y+Y*Z+Z*X)*2
    end.

-doc """
Returns the volume of the bounding volume
""".
-spec volume(e3d_bv()) -> float().
volume({Min = {Minx,_,_}, Max = {MaxX,_,_}}) ->
    if Minx > MaxX -> 0.0;
       true ->
	    {X,Y,Z} = e3d_vec:sub(Max, Min),
	    X*Y*Z
    end.

-doc """
Returns true if point is inside bounding volume
""".
-spec inside(point(), e3d_bv()) -> boolean().
inside({V30,V31,V32}, {{V10,V11,V12}, {V20,V21,V22}}) ->
    V10 =< V30 andalso V30 =< V20 andalso
	V11 =< V31 andalso V31 =< V21 andalso
	V12 =< V32 andalso V32 =< V22;
inside(Point, {Center, DistSqr}) when is_number(DistSqr) ->
    dist_sqr(Center, Point) =< DistSqr;
inside(Point, {{CX,CY,CZ}=_Center, DistSqr, Height, Matrix})
  when is_number(DistSqr), is_number(Height) ->
    {X,Y,Z}=e3d_mat:mul_vector(Matrix,Point),
    (abs(Y - CY) =< Height) andalso
        (e3d_vec:dist_sqr({CX,Y,CZ}, {X,Y,Z}) =< DistSqr).


-doc """
Returns the largest dimension of the bounding box,
1 = X, 2 = Y, Z = 3  undefined = if zero dimension
""".

-spec max_extent(e3d_bbox()) -> undefined | 1 | 2 | 3.

max_extent({Min, Max}) ->
    {X,Y,Z} = e3d_vec:sub(Max, Min),
    if X > Y, X > Z -> 1;
       Y > Z -> 2;
       Y =:= Z, Z =< 0.0 -> undefined; %% Zero
       true -> 3
    end.

-doc """
Tests if #ray{} hits BB
""".

-spec hit(e3d_ray(), e3d_bbox()) -> boolean().
hit(#ray{d=Dir}=Ray, BB) ->
    Swap = inv_sign(Dir),
    hit(Ray, Swap, BB).

-spec hit(e3d_ray(), {vector(), {boolean(), boolean(), boolean()}}, e3d_bbox()) -> boolean().
hit(#ray{o={Ox,Oy,Oz},n=Near,f=Far}, {{Ix,Iy,Iz},{Sx,Sy,Sz}}, {{MIx,MIy,MIz},{MAx,MAy,MAz}}) ->
    T0x = (MIx-Ox)*Ix, T1x = (MAx-Ox)*Ix,
    {Nx,Fx} = case Sx of
		  false -> {max(T0x,Near), min(T1x,Far)};
		  true  -> {max(T1x,Near), min(T0x,Far)}
	      end,
    if Nx < Fx ->
	    T0y = (MIy-Oy)*Iy, T1y = (MAy-Oy)*Iy,
	    {Ny,Fy} = case Sy of
			  false -> {max(T0y,Nx), min(T1y,Fx)};
			  true  -> {max(T1y,Nx), min(T0y,Fx)}
		      end,
	    if Ny < Fy ->
		    T0z = (MIz-Oz)*Iz, T1z = (MAz-Oz)*Iz,
		    {Nz,Fz} = case Sz of
				  false -> {max(T0z,Ny), min(T1z,Fy)};
				  true  -> {max(T1z,Ny), min(T0z,Fy)}
			      end,
		    Nz < Fz;
	       true ->
		    false
	    end;
       true ->
	    false
    end.

inv_sign({X,Y,Z}) ->
    {{inv(X),inv(Y),inv(Z)},  {X < 0.0, Y < 0.0, Z < 0.0}}.
inv(N) ->
    try 1.0/N
    catch _:_ ->
	    ?E3D_INFINITY
    end.

%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%% Internals
max_point(Max0 = {V20,V21,V22}, Max1 = {V30,V31,V32}) ->
    if V20 >= V30  ->
	    if V21 >= V31 ->
		    if V22 >= V32 -> Max0;
		       true -> {V20,V21,V32}
		    end;
	       true -> {V20, V31, erlang:max(V22,V32)}
	    end;
       true ->
	    if V31 >= V21 ->
		    if V32 >= V22 -> Max1;
		       true -> {V30,V31,V22}
		    end;
	       true -> {V30, V21, erlang:max(V22,V32)}
	    end
    end.

bounding_box_1([{X,_,_}|_]=Vs, X0, X1, Y0, Y1, Z0, Z1) when X < X0 ->
    bounding_box_1(Vs, X, X1, Y0, Y1, Z0, Z1);
bounding_box_1([{X,_,_}|_]=Vs, X0, X1, Y0, Y1, Z0, Z1) when X > X1 ->
    bounding_box_1(Vs, X0, X, Y0, Y1, Z0, Z1);
bounding_box_1([{_,Y,_}|_]=Vs, X0, X1, Y0, Y1, Z0, Z1) when Y < Y0 ->
    bounding_box_1(Vs, X0, X1, Y, Y1, Z0, Z1);
bounding_box_1([{_,Y,_}|_]=Vs, X0, X1, Y0, Y1, Z0, Z1) when Y > Y1 ->
    bounding_box_1(Vs, X0, X1, Y0, Y, Z0, Z1);
bounding_box_1([{_,_,Z}|_]=Vs, X0, X1, Y0, Y1, Z0, Z1) when Z < Z0 ->
    bounding_box_1(Vs, X0, X1, Y0, Y1, Z, Z1);
bounding_box_1([{_,_,Z}|_]=Vs, X0, X1, Y0, Y1, Z0, Z1) when Z > Z1 ->
    bounding_box_1(Vs, X0, X1, Y0, Y1, Z0, Z);
bounding_box_1([_|Vs], X0, X1, Y0, Y1, Z0, Z1) ->
    bounding_box_1(Vs, X0, X1, Y0, Y1, Z0, Z1);
bounding_box_1([], X0, X1, Y0, Y1, Z0, Z1) ->
    {{X0,Y0,Z0},{X1,Y1,Z1}}.

%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
eigen_vecs(Vs) ->
    Fs = quickhull(Vs),
    SymMat = covariance_matrix(Fs),
    {Vals,{X1,Y1,Z1,X2,Y2,Z2,X3,Y3,Z3}} = e3d_mat:eigenv3(SymMat),
    {Vals,{{X1,Y1,Z1},
	   {X2,Y2,Z2},
	   {X3,Y3,Z3}}}.

%%%%%%%%%%%%%%%%%%%%%%%%%%% QHULL %%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
-record(hull, {f,p,os}).
%% Splits a point soup in a convex-triangle-hull.
quickhull([V1,V2|Vs0]) when is_list(Vs0) ->
    %% Init find an initial triangle..
    [M1,M2] = if V1 < V2 -> [V1,V2]; true -> [V2,V1] end,
    {T1,T2,[T30|Vs1]} = minmax_x(Vs0,M1,M2,[]),
    Cen = average([T1,T2]),
    Vec = e3d_vec:norm_sub(T2,Cen),
    Max = fun(V) ->
		  {VVec,Vd} = vec_dist(V,Cen),
		  A = (1-abs(dot(VVec,Vec))),
		  Vd*A
	  end,
    {T3,Vs2} = max_zy(Vs1,Max,Max(T30),T30,[]),
    %% Create the initial hull of two faces
    F1 = #hull{p=Plane} = hull([T1,T2,T3]),
    F2 = hull([T1,T3,T2]),
    %% Split vertices on each plane
    {F1L,F2L} = initial_split(Vs2,Plane,0.0,[],0.0,[]),
    %% Expand hull
    quickhull2([F1#hull{os=F1L},F2#hull{os=F2L}],[]).

quickhull2([This=#hull{os=[]}|Rest], Completed) ->
    quickhull2(Rest,[This|Completed]);
quickhull2([#hull{f=Face,os=[New|Os0]}|Rest], Completed) ->
    Eds0 = mk_eds(Face,gb_sets:empty()),
    {Eds,Os,Unchanged} =
	remove_seen_hull(Completed++Rest,Eds0,New,Os0,[]),
    NewHulls = create_new_hulls(Eds,Os,New,[]),
    quickhull2(NewHulls++Unchanged, []);
quickhull2([],Completed) ->
    [Vs|| #hull{f=Vs} <- Completed].

remove_seen_hull([This=#hull{p=Plane,f=F,os=Os}|R],
		 Eds0,Point,Os0,Ignore) ->
    case check_plane(Point,Plane) of
	{true,_} ->
	    remove_seen_hull(R,mk_eds(F,Eds0),Point,Os++Os0,Ignore);
	{false,_} ->
	    remove_seen_hull(R,Eds0,Point,Os0,[This|Ignore])
    end;
remove_seen_hull([],Eds,_,Os,Ignored) ->
    {gb_sets:to_list(Eds),Os,Ignored}.

create_new_hulls([{V1,V2}|R],Os0,Point,Acc) ->
    Hull = #hull{p=Plane} = hull([V1,V2,Point]),
    {Os,Inside} = split_outside(Os0,Plane,0.0,[],[]),
    create_new_hulls(R,Inside,Point,[Hull#hull{os=Os}|Acc]);
create_new_hulls([],_Inside,_,Acc) ->
    Acc.

split_outside([V|R],Plane,Worst,InFront0,Behind) ->
    case check_plane(V,Plane) of
	{true,D} ->
	    {WP,InFront} = worst(V,D,Worst,InFront0),
	    split_outside(R,Plane,WP,InFront,Behind);
	{false,_} ->
	    split_outside(R,Plane,Worst,InFront0,[V|Behind])
    end;
split_outside([],_,_,InFront,Behind) ->
    {InFront,Behind}.

mk_eds([V1,V2,V3],T0) ->
    T1 = add_edge(V1,V2,T0),
    T2 = add_edge(V2,V3,T1),
    add_edge(V3,V1,T2).

add_edge(V1,V2,T) ->
    %% Add only border edges
    case gb_sets:is_member({V2,V1}, T) of
	true -> gb_sets:delete({V2,V1},T);
	false -> gb_sets:add_element({V1,V2},T)
    end.

check_plane(V,{PC,PN}) ->
    {Vec,D} = vec_dist(V,PC),
    A = dot(Vec,PN),
    if A > 0 -> % 1.0e-6 ->
	    {true, D*A};
       true ->%%A < 1.0e-6 ->
	    {false,-D*A}
    end.

minmax_x([This|R],Old,Max,Acc) when This < Old ->
    minmax_x(R,This,Max,[Old|Acc]);
minmax_x([This|R],Min,Old,Acc) when This > Old ->
    minmax_x(R,Min,This,[Old|Acc]);
minmax_x([This|R],Min,Max,Acc) ->
    minmax_x(R,Min,Max,[This|Acc]);
minmax_x([],Min,Max,Acc) ->
    {Min,Max,Acc}.

max_zy([This|R],Test,Val,BestSoFar,Acc) ->
    case Test(This) of
	Better when Better > Val ->
	    max_zy(R,Test,Better,This,[BestSoFar|Acc]);
	_Worse ->
	    max_zy(R,Test,Val,BestSoFar,[This|Acc])
    end;
max_zy([],_,_,Best,Acc) -> {Best,Acc}.

initial_split([V|Vs],Plane,WP0,Pos0,WN0,Neg0) ->
    case check_plane(V,Plane) of
	{true,D} ->
	    {WP,Pos} = worst(V,D,WP0,Pos0),
	    initial_split(Vs,Plane,WP,Pos,WN0,Neg0);
	{false,D} ->
	    {WN,Neg} =worst(V,D,WN0,Neg0),
	    initial_split(Vs,Plane,WP0,Pos0,WN,Neg)
    end;
initial_split([],_,_,Pos,_,Neg) ->
    {Pos,Neg}.

worst(V,This,D,[W|List]) when This < D ->
    {D,[W,V|List]};
worst(V,D,_Worst,List) ->
    {D,[V|List]}.

hull(Vs) ->
    #hull{f=Vs,p={average(Vs),normal(Vs)}}.

vec_dist({V10,V11,V12}, {V20,V21,V22})
  when is_float(V10), is_float(V11), is_float(V12),
       is_float(V20), is_float(V21), is_float(V22)->
    X = V10-V20,
    Y = V11-V21,
    Z = V12-V22,
    try
	D = math:sqrt(X*X+Y*Y+Z*Z),
	{{X/D,Y/D,Z/D},D}
    catch error:badarith ->
	    {{0.0,0.0,0.0},0.0}
    end.

%%%%%%%%%%%%%%%%%%%%% QHULL %%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%



%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%% Creates a Symmetric covariance matrix from a list of triangles.
covariance_matrix(Faces) ->
    N = length(Faces),
    C0 = foldl(fun(Vs,Acc) -> add(average(Vs),Acc) end,
	       {0.0,0.0,0.0}, Faces),
    {Cx,Cy,Cz} = e3d_vec:mul(C0,1/N),
    M0 = foldl(fun([{X00,Y00,Z00},{X10,Y10,Z10},{X20,Y20,Z20}],
		   {M11,M12,M13,M22,M23,M33}) ->
		       X0=X00-Cx,X1=X10-Cx,X2=X20-Cx,
		       Y0=Y00-Cy,Y1=Y10-Cy,Y2=Y20-Cy,
		       Z0=Z00-Cz,Z1=Z10-Cz,Z2=Z20-Cz,
		       {X0*X0+X1*X1+X2*X2+M11,
			X0*Y0+X1*Y1+X2*Y2+M12,
			X0*Z0+X1*Z1+X2*Z2+M13,
			Y0*Y0+Y1*Y1+Y2*Y2+M22,
			Y0*Z0+Y1*Z1+Y2*Z2+M23,
			Z0*Z0+Z1*Z1+Z2*Z2+M33}
	       end,{0.0,0.0,0.0,0.0,0.0,0.0},Faces),
    {M11,M21=M12,M31=M13,M22,M32=M23,M33} = M0,
    D = 3*N,
    {M11/D, M12/D, M13/D,
     M21/D, M22/D, M23/D,
     M31/D, M32/D, M33/D}.
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

%%%%%%%%%%%%%%%%%%%%%%%%%%% 2D HULL AND OBB %%%%%%%%%%%%%%%%%%%%%%%%%%%%%

-type point2d() :: {number(), number()}.

%% convex_hull_2d(Points) -> [{X,Y}]
%%  The convex hull (Andrew's monotone chain) of the 2D points {X,Y}, or of
%%  the 3D points {X,Y,Z} projected on the XY plane, in CCW order.
-spec convex_hull_2d([point2d() | e3d_vec:point()]) -> [point2d()].
convex_hull_2d(Points) ->
    Sorted = lists:usort([hull2d_xy(P) || P <- Points]),
    case Sorted of
        [] ->
            [];
        [_] ->
            Sorted;
        _ ->
            Lower = hull2d_chain(Sorted),
            Upper = hull2d_chain(lists:reverse(Sorted)),
            lists:droplast(Lower) ++ lists:droplast(Upper)
    end.

hull2d_xy({X, Y}) -> {X, Y};
hull2d_xy({X, Y, _}) -> {X, Y}.

hull2d_chain(Points) ->
    Lp = lists:foldl(fun hull2d_add/2, [], Points),
    lists:reverse(Lp).

hull2d_add(Point, [B, A | Rest] = Acc) ->
    case hull2d_cross(A, B, Point) =< 0.0 of
        true ->
            hull2d_add(Point, [A | Rest]);
        false ->
            [Point | Acc]
    end;
hull2d_add(Point, Acc) ->
    [Point | Acc].

hull2d_cross({X1, Y1}, {X2, Y2}, {X3, Y3}) ->
    ((X2 - X1) * (Y3 - Y1)) - ((Y2 - Y1) * (X3 - X1)).

%% min_area_obb_2d(Hull) -> {Angle, Area}
%%  The minimum-area oriented bounding box of the convex hull Hull: Angle is
%%  the direction of a hull edge in degrees; rotate by -Angle to align the OBB.
-spec min_area_obb_2d([point2d()]) -> {float(), float()}.
min_area_obb_2d(Hull) when length(Hull) < 2 ->
    {0.0, 0.0};
min_area_obb_2d(Hull) ->
    Edges = obb2d_edges(Hull),
    {Angle, Area} = lists:foldl(fun({A, B}, {BestAngle, BestArea}) ->
                                        {DX, DY} = obb2d_sub(B, A),
                                        AngleRad = math:atan2(DY, DX),
                                        {{MinX, MinY}, {MaxX, MaxY}} =
                                            obb_bounds_2d(Hull, AngleRad),
                                        Area0 = (MaxX - MinX) * (MaxY - MinY),
                                        case Area0 < BestArea of
                                            true -> {AngleRad, Area0};
                                            false -> {BestAngle, BestArea}
                                        end
                                end, {0.0, 1.0e308}, Edges),
    {(Angle * 180.0) / math:pi(), Area}.

obb2d_edges([_]) ->
    [];
obb2d_edges(Hull) ->
    lists:zip(Hull, tl(Hull) ++ [hd(Hull)]).

%% obb_bounds_2d(Hull, Angle) -> {{MinX,MinY},{MaxX,MaxY}}
%%  The bounds of the points of Hull in the system rotated by -Angle (radians).
-spec obb_bounds_2d([point2d(), ...], float()) ->
          {{float(), float()}, {float(), float()}}.
obb_bounds_2d(Hull, Angle) ->
    Cos = math:cos(Angle),
    Sin = math:sin(Angle),
    Rotated = [{(X * Cos) + (Y * Sin), ((-X) * Sin) + (Y * Cos)}
               || {X, Y} <- Hull],
    Xs = [X || {X, _Y} <- Rotated],
    Ys = [Y || {_X, Y} <- Rotated],
    {{lists:min(Xs), lists:min(Ys)},
     {lists:max(Xs), lists:max(Ys)}}.

obb2d_sub({X1, Y1}, {X2, Y2}) ->
    {X1 - X2, Y1 - Y2}.
