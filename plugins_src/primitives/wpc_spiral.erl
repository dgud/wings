%%
%%  wpc_spiral.erl --
%%
%%     A semi-simple semi-automatic UV-mapping semi-plugin.
%%
%%  Copyright (c) 2001-2011 Jakob Cederlund, Bjorn Gustavsson
%%
%%  See the file "license.terms" for information on usage and redistribution
%%  of this file, and for a DISCLAIMER OF ALL WARRANTIES.
%%
%%     $Id$
%%

-module(wpc_spiral).
-export([init/0,menu/2,command/2]).

-import(math, [cos/1,sin/1,pi/0]).
-include_lib("wings/intl_tools/wings_intl.hrl").

init() ->
    true.

menu({shape}, []) ->
    spiral_menu();
menu({shape}, Menu) ->
    Menu ++ [separator|spiral_menu()];
menu(_, Menu) -> Menu.

spiral_menu() ->
    [{?__(1,"Spiral"),spiral,[option]},
     {?__(2,"Spring"),spring,[option]}].

command({shape,{spiral,Ask}}, St) -> make_spiral(Ask, St);
command({shape,{spring,Ask}}, St) -> make_spring(Ask, St);
command(_, _) -> next.

%%% The rest are local functions.

make_spiral(Ask, St) when is_atom(Ask) ->
    Qs = [
        {label_column, [
            {?__(2,"Loops"), {text, 2,[{range,{1,32}}]}},
            {?__(3,"Segments"), {text, 16,[{range,{3,128}}]}},
            {?__(4,"Sections"), {text, 8,[{range,{2,64}}]}}
        ]},
        wings_shapes_uv:create_uv_dlg(),
	wings_shapes:transform_obj_dlg()],
    wings_dialog:dialog_preview({shape,spiral}, Ask, ?__(1,"Create Spiral"), Qs, St);
make_spiral([L,Ns,Nl,{create_uv,CreateUV}|Transf], _) ->
    Vs0 = spiral_vertices(Ns, Nl, L),
    Vs = wings_shapes:transform_obj(Transf, Vs0),
    Fs = spiral_faces(CreateUV, Ns, Nl, L, Vs0),
    {new_shape,"spiral",Fs,Vs}.

make_spring(Ask, St) when is_atom(Ask) ->
    Qs = [
        {label_column, [
            {?__(2,"Loops"), {text, 2,[{range,{1,32}}]}},
            {?__(3,"Segments"), {text, 16,[{range,{3,128}}]}},
            {?__(4,"Sections"), {text, 8,[{range,{2,64}}]}}
        ]},
        wings_shapes_uv:create_uv_dlg(),
	wings_shapes:transform_obj_dlg()],
    wings_dialog:dialog_preview({shape,spring}, Ask, ?__(1,"Create Spring"), Qs, St);
make_spring([L,Ns,Nl,{create_uv,CreateUV}|Transf], _) ->
    Vs0 = spiral_vertices2(Ns, Nl, L),
    Vs = wings_shapes:transform_obj(Transf, Vs0),
    Fs = spiral_faces(CreateUV, Ns, Nl, L, Vs0),
    {new_shape,"spring",Fs,Vs}.

%% The faces of the spiral and the spring, which share the vertex order of
%% spiral_vertices/3 and spiral_vertices2/3: Nl*2 circles along the body,
%% each of Ns*L points around the tube.
spiral_faces(CreateUV, Ns0, Nl, L, Vs) ->
    Nl2 = Nl*2,
    Ns = Ns0*L,
    CapB = lists:seq(Ns-1, Ns*Nl2-1, Ns),
    CapA = lists:seq((Nl2-1)*Ns, 0, -Ns),
    IJs = [{I, J} || J <- lists:seq(0, Nl2 - 1), I <- lists:seq(0, Ns - 2)],
    case CreateUV of
        false ->
            [CapB, CapA | [spiral_face(I, J, Ns, Nl2) || {I, J} <- IJs]];
        true ->
            Vt = list_to_tuple(Vs),
            {UvFun, Scale} = spiral_uv_fun(Vt, Ns, Nl2),
            Factor = Scale*Scale,
            [spiral_cap(CapB, {0.375,0.125}, Vt, Factor),
             spiral_cap(CapA, {0.125,0.125}, Vt, Factor) |
             [{default, spiral_face(I, J, Ns, Nl2), UvFun(I, J), none, none}
              || {I, J} <- IJs]]
    end.

spiral_face(I, J, Ns, Nl2) ->
    [(I+1) rem Ns + J*Ns, I + J*Ns,
     I + ((J+1) rem Nl2)*Ns, (I+1) rem Ns + ((J+1) rem Nl2)*Ns].

%% UV layout: the body is cut near the middle of its length into two strips
%% stacked in the upper three quarters, with the proportions of the real
%% lengths; the two end caps are polygons in the lower quarter, sized to
%% keep the texture scale of the body.
spiral_uv_fun(Vt, Ns, Nl2) ->
    Pos = fun(K, N) ->
              element(N + (K rem Nl2)*Ns + 1, Vt)
          end,
    {Cum, Lv} = wings_shapes_uv:lengths(Pos, Nl2, Ns, false),
    {Rect, Scale} = wings_shapes_uv:split_strip(Cum, Lv, {0.25, 0.75}),
    UvFun =
        fun(I, J) ->
            {U0, U1, V0, V1} = Rect(I, J/Nl2, (J+1)/Nl2),
            [{U1,V0},{U0,V0},{U0,V1},{U1,V1}]
        end,
    {UvFun, Scale}.

spiral_cap(Idx, Center, Vt, Factor) ->
    Ps = [element(V+1, Vt) || V <- Idx],
    R = min(0.12, wings_shapes_uv:cap_radius(Ps, Factor)),
    wings_shapes_uv:cap_face(Idx, Center, R).

spiral_circle(N, Y, R, D, L) ->
    Delta= pi()*2 / N,
    [{(R+I*D)*cos(I*Delta), Y, (R+I*D)*sin(I*Delta)} ||
	I <- lists:seq(0, L*N-1)].

spiral_vertices(Ns, Nl, L) ->
    Nl2 = Nl*2,
    Delta= 2*pi() / Nl2,
    PosAndRads= [{0.25*sin(I*Delta), 0.75 + 0.25*cos(I*Delta)} ||
		    I <- lists:seq(0, Nl2 - 1)],
    Circles= [spiral_circle(Ns, Pos, Rad, 0.05, L) ||
		 {Pos, Rad} <- PosAndRads],
    lists:flatten(Circles).

spiral_circle2(N, Y, R, D, L) ->
    Delta= pi()*2 / N,
    [{R*cos(I*Delta), Y+I*D, R*sin(I*Delta)} || I <- lists:seq(0, L*N-1)].

spiral_vertices2(Ns, Nl, L) ->
    Nl2 = Nl*2,
    Delta= 2*pi() / Nl2,
    PosAndRads= [{0.25*sin(I*Delta), 0.75 + 0.25*cos(I*Delta)} ||
		    I <- lists:seq(0, Nl2 - 1)],
    Circles= [spiral_circle2(Ns, Pos, Rad, 0.05, L) ||
		 {Pos, Rad} <- PosAndRads],
    lists:flatten(Circles).
