%%
%%  wings_va.erl --
%%
%%     This module implements vertex attributes.
%%
%%  Copyright (c) 2009-2011 Bjorn Gustavsson
%%
%%  See the file "license.terms" for information on usage and redistribution
%%  of this file, and for a DISCLAIMER OF ALL WARRANTIES.
%%
%%     $Id$
%%
-module(wings_va).
-export([set_vertex_color/3,set_edge_color/3,set_face_color/3,set_body_color/2,
	 any_attributes/1,any_colors/1,any_uvs/1,
	 face_attr/3,face_attr/4,face_pos_attr/4,fold/5,set_face_attrs/3,
	 face_mixed_attrs/2,
	 all/2,edge_attrs/3,edge_attrs/4,set_edge_attrs/4,set_both_edge_attrs/4,
	 set_edge_attrs/2,set_edge_uvs/2,set_edge_colors/2,del_edge_attrs/2,
	 set_edge_color/4,blend_edge_color/4,
	 vtx_attrs/2,vtx_attrs/3,attr/2,new_attr/2,average_attrs/1,average_attrs/2,
	 set_vtx_face_uvs/4,
	 remove/2,remove/3,renumber/2,merge/2,gc/1,any_update/2,
	 uv_move_data/2,uv_move/3,corners/2,uv_wedge/3,uv_wedge_delta/2,uv_class/3,uv_class_color/1,uv_set/3]).

-include("wings.hrl").

%% (eqWAlizer does not support improper lists, so this module does not
%% opt in to eqWAlizer; the specs are checked by Dialyzer.)

-import(lists, [any/2,member/2,sort/1,reverse/1]).
-export_type([all_attributes/0, uv_coords/0, vertex_color/0, color/0, uv/0]).

%% These functions build or take apart the improper list [Color|UV]
%% (kept for memory: a cons cell is one word less than a tuple).
%% eqWAlizer does not support improper lists; Dialyzer checks them.
-eqwalizer({nowarn_function, attr/2}).
-eqwalizer({nowarn_function, blend_color/3}).
-eqwalizer({nowarn_function, face_attr_color_uv/7}).
-eqwalizer({nowarn_function, face_mixed_attrs/2}).
-eqwalizer({nowarn_function, face_pos_attr_col_uv/7}).
-eqwalizer({nowarn_function, face_vtx_attr_color/6}).
-eqwalizer({nowarn_function, face_vtx_attr_uv/6}).
-eqwalizer({nowarn_function, fold/5}).
-eqwalizer({nowarn_function, new_attr/2}).
-eqwalizer({nowarn_function, remove/2}).
-eqwalizer({nowarn_function, set_color/3}).
-eqwalizer({nowarn_function, set_vtx_face_uvs/4}).

%% The attributes of a vertex on one side of an edge: an improper list
%% [Color|UV], where either part can be 'none', or 'none' for neither.
-type all_attributes() :: 'none' | nonempty_improper_list(color(), uv()).
-type color() :: vertex_color() | 'none'.
-type vertex_color() :: {float(),float(),float()}.
-type uv() :: uv_coords() | 'none'.
-type uv_coords() :: {float(),float()}.
-type side() :: 'left'|'right'|face_num().

-type edge_num() :: wings_edge:edge_num().
-type face_num() :: wings_face:face_num().
-type vertex_num() :: wings_vertex:vertex_num().

-spec set_vertex_color(gb_sets:set(vertex_num()), color(), #we{}) -> #we{}.
set_vertex_color(Vs, Color, We) ->
    gb_sets:fold(fun(V, W) ->
			 set_vertex_color_1(V, Color, W)
		 end, We, Vs).

-spec set_edge_color(gb_sets:set(edge_num()), color(), #we{}) -> #we{}.
set_edge_color(Es, Color, We) ->
    gb_sets:fold(fun(E, W) ->
			 set_edge_color_1(E, Color, W)
		 end, We, Es).

-spec set_face_color(gb_sets:set(face_num()), color(), #we{}) -> #we{}.
set_face_color(Fs, Color, We) ->
    gb_sets:fold(fun(F, W) ->
			 set_face_color_1(F, Color, W)
		 end, We, Fs).

-spec set_body_color(color(), #we{}) -> #we{}.
set_body_color(Color, #we{es=Etab,lv=Lva0,rv=Rva0}=We) ->
    Update = fun(E, _, Tab) ->
		     set_color(E, Color, Tab)
	     end,
    Lva = array:sparse_foldl(Update, Lva0, Etab),
    Rva = array:sparse_foldl(Update, Rva0, Etab),
    We#we{lv=Lva,rv=Rva}.

%% any_attributes(We) -> true|false.
%%  Find out whether We has any attributes at all.
%%
-spec any_attributes(#we{}) -> boolean().
any_attributes(#we{lv=none,rv=none}) -> false;
any_attributes(_) -> true.

%% any_colors(We) -> true|false.
%%  Find out whether We has any vertex colors.
%%
-spec any_colors(#we{}) -> boolean().
any_colors(#we{lv=none,rv=none}) -> false;
any_colors(#we{lv=Lva,rv=Rva}) ->
    any_colors_1(Lva) orelse any_colors_1(Rva).

%% any_uvs(We) -> true|false.
%%  Find out whether We has any vertex colors.
%%
-spec any_uvs(#we{}) -> boolean().
any_uvs(#we{lv=none,rv=none}) -> false;
any_uvs(#we{lv=Lva,rv=Rva}) ->
    any_uvs_1(Lva) orelse any_uvs_1(Rva).


%% face_attr(What, Face, We) -> [Attribute]
%%  Return vertex attributes for all vertices in the face.
%%
-spec face_attr(uv, face_num(), #we{}) -> [uv()];
               (color, face_num(), #we{}) -> [color()];
               (nonempty_improper_list(color, uv), face_num(), #we{}) ->
                       [nonempty_improper_list(color(), uv())];
               (nonempty_improper_list(vertex, uv), face_num(), #we{}) ->
                       [nonempty_improper_list(vertex_num(), uv())];
               (nonempty_improper_list(vertex, color), face_num(), #we{}) ->
                       [nonempty_improper_list(vertex_num(), color())].
face_attr(What, Face, #we{fs=Ftab}=We) when Ftab =/= undefined ->
    Edge = gb_trees:get(Face, Ftab),
    face_attr(What, Face, Edge, We).

%% face_attr(What, Face, Edge, We) -> [Attribute]
%%     What = uv | color | [vertex|uv] | [vertex|color]
%%     Attribute = {_,_,_} | {_,_} | none
%%  Return vertex attributes for the all vertices in the face.
%%
-spec face_attr(uv, face_num(), edge_num(), #we{}) -> [uv()];
               (color, face_num(), edge_num(), #we{}) -> [color()];
               (nonempty_improper_list(color, uv), face_num(), edge_num(), #we{}) ->
                       [nonempty_improper_list(color(), uv())];
               (nonempty_improper_list(vertex, uv), face_num(), edge_num(), #we{}) ->
                       [nonempty_improper_list(vertex_num(), uv())];
               (nonempty_improper_list(vertex, color), face_num(), edge_num(), #we{}) ->
                       [nonempty_improper_list(vertex_num(), color())].
face_attr(uv, Face, Edge, #we{es=Etab,lv=Lva,rv=Rva}) ->
    face_attr_uv(Edge, Etab, Lva, Rva, Face, Edge, []);
face_attr(color, Face, Edge, #we{es=Etab,lv=Lva,rv=Rva}) ->
    face_attr_color(Edge, Etab, Lva, Rva, Face, Edge, []);
face_attr([color|uv], Face, Edge, #we{es=Etab,lv=Lva,rv=Rva}) ->
    face_attr_color_uv(Edge, Etab, Lva, Rva, Face, Edge, []);
face_attr([vertex|uv], Face, Edge, #we{es=Etab,lv=Lva,rv=Rva}) ->
    face_vtx_attr_uv(Edge, Etab, Face, {Lva,Rva}, Edge, []);
face_attr([vertex|color], Face, Edge, #we{es=Etab,lv=Lva,rv=Rva}) ->
    face_vtx_attr_color(Edge, Etab, Face, {Lva,Rva}, Edge, []).

%% Returns {[VsPos],[Info]}
-spec face_pos_attr(uv, face_num(), edge_num(), #we{}) ->
                           {[e3d_vec:point()], [uv()]};
                   (color, face_num(), edge_num(), #we{}) ->
                           {[e3d_vec:point()], [color()]};
                   (nonempty_improper_list(color, uv), face_num(), edge_num(), #we{}) ->
                           {[e3d_vec:point()], [nonempty_improper_list(color(), uv())]}.
face_pos_attr(uv, Face, Edge, #we{es=Etab,vp=Vtab,lv=Lva,rv=Rva}) ->
    face_pos_attr_uv(Edge, Etab, {Vtab,Lva,Rva}, Face, Edge, [], []);
face_pos_attr(color, Face, Edge, #we{es=Etab,vp=Vtab,lv=Lva,rv=Rva}) ->
    face_pos_attr_color(Edge, Etab, {Vtab,Lva,Rva}, Face, Edge, [], []);
face_pos_attr([color|uv], Face, Edge, #we{es=Etab,vp=Vtab,lv=Lva,rv=Rva}) ->
    face_pos_attr_col_uv(Edge, Etab, {Vtab,Lva,Rva}, Face, Edge, [], []).

-spec fold(uv | color, Fun, Acc, face_num(), #we{}) -> Acc when
      Fun :: fun((vertex_num(), uv() | color(), Acc) -> Acc).
fold(uv, F, Acc, Face, #we{es=Etab,fs=Ftab,lv=Lva,rv=Rva}) ->
    Edge = gb_trees:get(Face, Ftab),
    fold_uv(F, Acc, Face, Edge, Edge, {Etab,Lva,Rva}, not_done);
fold(color, F, Acc, Face, #we{es=Etab,fs=Ftab,lv=Lva,rv=Rva}) ->
    Edge = gb_trees:get(Face, Ftab),
    fold_color(F, Acc, Face, Edge, Edge, {Etab,Lva,Rva}, not_done).

%% face_mixed_attrs(Face, We) -> Attrs
%%       Attr = opaque representation of attributes
%%  Returns the averaged attributes for all vertices in the face.
%%
-spec face_mixed_attrs(face_num(), #we{}) -> all_attributes().
face_mixed_attrs(_, #we{lv=none,rv=none}) ->
    none;
face_mixed_attrs(Face, #we{fs=Ftab,es=Etab,lv=Lva,rv=Rva}) ->
    Edge = gb_trees:get(Face, Ftab),
    Attrs = face_attr(Edge, Etab, Lva, Rva, Face, Edge, []),
    average(Attrs).

%% set_face_attrs(Face, Attrs, We0) -> We
%%       Attrs = opaque representation of attributes
%%  Assign the attributes Attrs to all vertices in
%%  face Face.
%%
-spec set_face_attrs(face_num(), all_attributes(), #we{}) -> #we{}.
set_face_attrs(Face, Attr, We) ->
    set_face_color_1(Face, Attr, We).

%% all(uv|color, We) -> OrderedSet.
%%  Return an ordered set containing all UV coordinates or
%%  vertex colors.
%%
-spec all(uv, #we{}) -> [uv_coords()];
         (color, #we{}) -> [vertex_color()].
all(uv, #we{}=We) -> all_1(2, We);
all(color, #we{}=We) -> all_1(3, We).

%% edge_attrs(Edge, Side, We) -> Attr
%%       Side = left | right | Face | {other,Face}
%%       Attr = opaque representation of attributes
%%  Return the attributes for the edge on the given side.
%%  If Side is 'left', the attributes for the 'va' vertex
%%  will be returned, and if Side is 'right', the attributes
%%  for the 've' vertex will be returned.
%%
-spec edge_attrs(edge_num(), side()|{other,face_num()}, #we{}) ->
    all_attributes().
edge_attrs(Edge, left, #we{lv=Lva}) ->
    aget(Edge, Lva);
edge_attrs(Edge, right, #we{rv=Rva}) ->
    aget(Edge, Rva);
edge_attrs(Edge, {other,Face}, #we{es=Etab,lv=Lva,rv=Rva}) ->
    case array:get(Edge, Etab) of
	#edge{rf=Face} ->
	    aget(Edge, Lva);
	#edge{lf=Face} ->
	    aget(Edge, Rva)
    end;
edge_attrs(Edge, Face, #we{es=Etab,lv=Lva,rv=Rva}) ->
    case array:get(Edge, Etab) of
	#edge{lf=Face} ->
	    aget(Edge, Lva);
	#edge{rf=Face} ->
	    aget(Edge, Rva)
    end.

%% edge_attrs(Edge, Side, Weight, We) -> Attr
%%       Side = left | right | Face
%%       Attr = opaque representation of attributes
%%  Return the mixed attributes for the vertices according
%%  to the following formula:
%%
%%     Attr = AttrForVe*Weight + AttrForVs*(1-Weight)
%%
-spec edge_attrs(edge_num(), side(), float(), #we{}) ->
    all_attributes().
edge_attrs(_Edge, left, _W, #we{lv=none,rv=none}) -> none;
edge_attrs(Edge, left, W, #we{es=Etab,lv=Lva,rv=Rva}) ->
    #edge{lf=Lf,ltpr=Ltpr} = array:get(Edge, Etab),
    La = aget(Edge, Lva),
    case array:get(Ltpr, Etab) of
	#edge{lf=Lf} ->
	    Lb = aget(Ltpr, Lva),
	    mix(W, Lb, La);
	#edge{rf=Lf} ->
	    Lb = aget(Ltpr, Rva),
	    mix(W, Lb, La)
    end;
edge_attrs(_Edge, right, _W, #we{lv=none,rv=none}) -> none;
edge_attrs(Edge, right, W, #we{es=Etab,lv=Lva,rv=Rva}) ->
    #edge{rf=Rf,rtpr=Rtpr} = array:get(Edge, Etab),
    Ra = aget(Edge, Rva),
    case array:get(Rtpr, Etab) of
	#edge{lf=Rf} ->
	    Rb = aget(Rtpr, Lva),
	    mix(W, Ra, Rb);
	#edge{rf=Rf} ->
	    Rb = aget(Rtpr, Rva),
	    mix(W, Ra, Rb)
    end;
edge_attrs(_Edge, _, _W, #we{lv=none,rv=none}) -> none;
edge_attrs(Edge, Face, W, #we{es=Etab,lv=Lva,rv=Rva}) ->
    case array:get(Edge, Etab) of
	#edge{lf=Face} when W =:= +0.0 ->
	    aget(Edge, Lva);
	#edge{lf=Face,ltpr=Ltpr} ->
	    La = aget(Edge, Lva),
	    case array:get(Ltpr, Etab) of
		#edge{lf=Face} ->
		    Lb = aget(Ltpr, Lva),
		    mix(W, Lb, La);
		#edge{rf=Face} ->
		    Lb = aget(Ltpr, Rva),
		    mix(W, Lb, La)
	    end;
	#edge{rf=Face} when W =:= 1.0 ->
	    aget(Edge, Rva);
	#edge{rf=Face,rtpr=Rtpr} ->
	    Ra = aget(Edge, Rva),
	    case array:get(Rtpr, Etab) of
		#edge{lf=Face} ->
		    Rb = aget(Rtpr, Lva),
		    mix(W, Ra, Rb);
		#edge{rf=Face} ->
		    Rb = aget(Rtpr, Rva),
		    mix(W, Ra, Rb)
	    end
    end.

%% set_edge_attrs(Edge, Side, Attr, We0) -> We
%%       Side = left | right | Face
%%       Attr = opaque representation of attributes
%%              (for instance obtained by calling edge_attrs/4)
%%  Set attributes for the 'vs' vertex for this edge if side
%%  is 'left' or for the 've' vertex for this edge if side
%%  is 'right'.
%%
-spec set_edge_attrs(edge_num(), side(), all_attributes(), #we{}) ->
    #we{}.
set_edge_attrs(Edge, left, Attr, #we{lv=Lva}=We) ->
    We#we{lv=aset(Edge, Attr, Lva)};
set_edge_attrs(Edge, right, Attr, #we{rv=Rva}=We) ->
    We#we{rv=aset(Edge, Attr, Rva)};
set_edge_attrs(Edge, Face, Attr, #we{es=Etab,lv=Lva,rv=Rva}=We) ->
    case array:get(Edge, Etab) of
	#edge{lf=Face} ->
	    We#we{lv=aset(Edge, Attr, Lva)};
	#edge{rf=Face} ->
	    We#we{rv=aset(Edge, Attr, Rva)}
    end.

%% set_both_edge_attrs(Edge, LeftAttr, RightAttr, We0) -> We
%%       LeftAttr, RightAttr = opaque representation of attributes
%%              (for instance obtained by calling edge_attrs/4)
%%  Set the attributes for both side of this edge.
%%
-spec set_both_edge_attrs(edge_num(), all_attributes(), all_attributes(), #we{}) ->
    #we{}.
set_both_edge_attrs(Edge, LeftAttr, RightAttr, #we{lv=Lva,rv=Rva}=We) ->
    We#we{lv=aset(Edge, LeftAttr, Lva),
	  rv=aset(Edge, RightAttr, Rva)}.

%% set_both_edge_attrs([{Edge,LeftUV,RightUV,LeftVC,RightVC}, We0) -> We
%%  Assign UV coordinates and vertex's color to the edges in the list.
%%
-spec set_edge_attrs([{edge_num(),LeftUV::uv(),RightUV::uv(),
                       LeftColor::color(),RightColor::color()}], #we{}) -> #we{}.
set_edge_attrs(List, #we{lv=Lva0,rv=Rva0}=We) ->
    {Lva,Rva} = set_edge_attrs_1(List, Lva0, Rva0),
    We#we{lv=Lva,rv=Rva}.

%% set_edge_uvs([{Edge,LeftUV,RightUV}, We0) -> We
%%  Assign UV coordinates to the edges in the list.
%%
-spec set_edge_uvs([{edge_num(),uv_coords(),uv_coords()}], #we{}) -> #we{}.
set_edge_uvs(List, #we{lv=Lva0,rv=Rva0}=We) ->
    {Lva,Rva} = set_edge_uvs_1(List, Lva0, Rva0),
    We#we{lv=Lva,rv=Rva}.

%% set_edge_colors([{Edge,LeftColor,RightColor}, We0) -> We
%%  Assign vertex colors to the edges in the list.
%%
-spec set_edge_colors([{edge_num(),vertex_color(),vertex_color()}], #we{}) -> #we{}.
set_edge_colors(List, #we{lv=Lva0,rv=Rva0}=We) ->
    {Lva,Rva} = set_edge_colors_1(List, Lva0, Rva0),
    We#we{lv=Lva,rv=Rva}.

%% set_edge_color(Edge, LeftColor, RightColor, We0) -> We
%%  Assign vertex colors to the edge Edge.
-spec set_edge_color(edge_num(), color(), color(), #we{}) -> #we{}.
set_edge_color(Edge, LeftCol, RightCol, #we{lv=Lva0,rv=Rva0}=We) ->
    Lva = set_color(Edge, LeftCol, Lva0),
    Rva = set_color(Edge, RightCol, Rva0),
    We#we{lv=Lva,rv=Rva}.

%% blend_edge_color(Edge, LeftColor, RightColor, We0) -> We
%%  Blend the current vertex colors and the new color to the edge.
-spec blend_edge_color(edge_num(), vertex_color(), vertex_color(), #we{}) -> #we{}.
blend_edge_color(Edge, LeftCol, RightCol, #we{lv=Lva0,rv=Rva0}=We) ->
    Lva = blend_color(Edge, LeftCol, Lva0),
    Rva = blend_color(Edge, RightCol, Rva0),
    We#we{lv=Lva,rv=Rva}.

%% del_edge_attrs(Edge, We0) -> We.
%%  Delete all vertex attributes for the given edge.
%%  Should only be use when an edge has been removed.
%%
-spec del_edge_attrs(edge_num(), #we{}) -> #we{}.
del_edge_attrs(Edge, #we{lv=Lva,rv=Rva}=We) ->
    We#we{lv=areset(Edge, Lva),
	  rv=areset(Edge, Rva)}.

%% vtx_attrs(Vertex, We) -> Attr.
%%       Attr = opaque representation of attributes
%%  Return the averaged attributes for vertex Vertex.
%%
-spec vtx_attrs(vertex_num(), #we{}) -> all_attributes().
vtx_attrs(V, #we{lv=Lva,rv=Rva}=We) ->
    Fun = fun(E, _, Rec, Acc) ->
		  case Rec of
		      #edge{vs=V} ->
			  [aget(E, Lva)|Acc];
		      #edge{ve=V} ->
			  [aget(E, Rva)|Acc]
		  end
	  end,
    average(wings_vertex:fold(Fun, [], V, We)).

%% vtx_attrs(Vertex, Face, We) -> Attr.
%%       Attr = opaque representation of attributes
%%  Return the attributes for vertex Vertex in face Face.
%%
-spec vtx_attrs(vertex_num(), face_num(), #we{}) ->
    all_attributes().
vtx_attrs(V, Face, #we{lv=Lva,rv=Rva}=We) ->
    Fun = fun(E, _, Rec, NotDone) ->
		  case Rec of
		      #edge{lf=Face,vs=V} ->
			  aget(E, Lva);
		      #edge{rf=Face,ve=V} ->
			  aget(E, Rva);
		      _ -> NotDone
		  end
	  end,
    wings_vertex:until(Fun, none, V, We).

%% attr(What, Attrs) -> [Attribute]
%%     What = uv | color | [vertex|uv] | [vertex|color]
%%     Attrs = opaque representation of attributes
%%   Given Attrs, an opaque collection of attributes,
%%   retrieve the attribute given by What.
%%
-spec attr(uv, all_attributes()) -> uv();
          (color, all_attributes()) -> color().
attr(uv, [_|UV]) -> UV;
attr(color, [Color|_]) -> Color;
attr(uv, none) -> none;
attr(color, none) -> none.

%% new_attr(Color, UV) -> Attrs
%%     Attrs = opaque representation of attributes
%%   Create an opaque collection of attributes given
%%   vertex color and UV coordinates.
%%
-spec new_attr(color(), uv()) -> all_attributes().
new_attr(none, none) -> none;
new_attr(Color, UV) -> [Color|UV].

%% new_attr(AttrA, AttrB) -> Attr
%%     AttrA, AttrB, Attr = opaque representation of attributes
%%   Average the attributes AttrA and AttrB
%%
-spec average_attrs(all_attributes(), all_attributes()) -> all_attributes().
average_attrs(AttrA, AttrB) ->
    mix(0.5, AttrA, AttrB).
-spec average_attrs([all_attributes()]) -> all_attributes().
average_attrs(List) ->
    average(List).

%% set_vtx_face_uvs(Vertex, [Face], UV, We0) -> We
%%  Set the UV coordinates for vertex Vertex in each face
%%  contained in the list of faces.
%%
-spec set_vtx_face_uvs(vertex_num(), [face_num()], uv(), #we{}) -> #we{}.
set_vtx_face_uvs(V, Fs, UV, #we{lv=Lva0,rv=Rva0}=We) ->
    {Lva,Rva} =
	wings_vertex:fold(
	  fun(Edge, _, #edge{vs=Va,ve=Vb,lf=Lf,rf=Rf}, {Lv,Rv}=Acc) ->
		  case V of
		      Va ->
			  case member(Lf, Fs)  of
			      true ->
				  case aget(Edge, Lv) of
				      none ->
					  {aset(Edge, [none|UV], Lv),Rv};
				      [_|UV] ->
					  Acc;
				      [Cl|_] ->
					  {aset(Edge, [Cl|UV], Lv),Rv}
				  end;
			      false -> Acc
			  end;
		      Vb ->
			  case member(Rf, Fs) of
			      true ->
				  case aget(Edge, Rv) of
				      none ->
					  {Lv,aset(Edge, [none|UV], Rv)};
				      [_|UV] ->
					  Acc;
				      [Cr|_] ->
					  {Lv,aset(Edge, [Cr|UV], Rv)}
				  end;
			      false -> Acc
			  end;
		      _ -> Acc
		  end
	  end, {Lva0,Rva0}, V, We),
    We#we{lv=Lva,rv=Rva}.

%% remove(What, We0) -> We
%%       What = all | color | uv
%%  Remove the specified kind of attributes from the object.
%%
-spec remove('color'|'uv'|'all', #we{}) -> #we{}.
remove(all, We) ->
    We#we{lv=none,rv=none};
remove(color, We) ->
    remove_1(fun(_, [_|none]) -> none;
		(_, [_|UV]) -> [none|UV]
	     end, We);
remove(uv, We) ->
    remove_1(fun(_, [none|_]) -> none;
		(_, [Color|_]) -> [Color|none]
	     end, We).

%% remove(What, We0) -> We
%%       What = all
%%  Remove the specified kind of attributes from the object.
%%
-spec remove('color'|'uv'|'all', [face_num()], #we{}) -> #we{}.
remove(_, _, #we{lv=none,rv=none}=We) ->
    We;
remove(all, Faces, #we{lv=Lva0,rv=Rva0}=We) ->
    F = fun(Face, _, E, Rec, {Lv,Rv}) ->
		case Rec of
		    #edge{lf=Face} ->
			{areset(E, Lv),Rv};
		    #edge{rf=Face} ->
			{Lv,areset(E, Rv)}
		end
	end,
    {Lva,Rva} = wings_face:fold_faces(F, {Lva0,Rva0}, Faces, We),
    We#we{lv=Lva,rv=Rva}.

%% renumber(GbTreesEdgeMap, We0) -> We
%%  Renumbers vertex attributes using EdgeMap, a gb_tree
%%  containing a mapping from the old edge numbers to the
%%  new edge numbers.
%%
-spec renumber(gb_trees:tree(edge_num(), edge_num()), #we{}) -> #we{}.
renumber(Emap, #we{lv=Lva0,rv=Rva0}=We) ->
    Update = fun(Edge0, Attr, Acc) ->
		     %% We may have vertex attributes left for
		     %% edges that have been deleted, so we must
		     %% be prepared to handle that.
		     case gb_trees:lookup(Edge0, Emap) of
			 none -> Acc;
			 {value,Edge} -> [{Edge,Attr}|Acc]
		     end
	     end,
    Lva = renumber_1(Update, Lva0),
    Rva = renumber_1(Update, Rva0),
    We#we{lv=Lva,rv=Rva}.

%% merge([We], We0) -> We
%%  Merge the vertex attributes from all We records in the first
%%  argument, storing the result into We0.
-spec merge([#we{}], #we{}) -> #we{}.
merge(Wes, We) ->
    {Lva,Rva} = merge_1(Wes, [], []),
    We#we{lv=Lva,rv=Rva}.

%% gc(We0) -> We
%%  Remove attributes for edges that no longer exists.
%%
-spec gc(#we{}) -> #we{}.
gc(#we{lv=Lva0,rv=Rva0,es=Etab}=We) ->
    Lva = gc_1(Lva0, Etab),
    Rva = gc_1(Rva0, Etab),
    We#we{lv=Lva,rv=Rva}.

%% any_update(We0, We1) -> true | false.
%%  Check whether there has been any change to vertex attributes.
%%  (Optimized for speed; may return false positives.)
%%
-spec any_update(#we{}, #we{}) -> boolean().
any_update(#we{lv=Lva,rv=Rva}, #we{lv=Lva,rv=Rva}) -> false;
any_update(_, _) -> true.

%%%
%%% Local functions.
%%%

set_vertex_color_1(V, Color, #we{lv=Lva0,rv=Rva0}=We) ->
    {Lva,Rva} = wings_vertex:fold(
		  fun(Edge, _Face, Rec0, {Lv,Rv}) ->
			  case Rec0 of
			      #edge{vs=V} ->
				  {set_color(Edge, Color, Lv),Rv};
			      #edge{ve=V} ->
				  {Lv,set_color(Edge, Color, Rv)}
			  end
		  end, {Lva0,Rva0}, V, We),
    We#we{lv=Lva,rv=Rva}.

set_edge_color_1(E, Color, #we{es=Etab,lv=Lva0,rv=Rva0}=We) ->
    Lva1 = set_color(E, Color, Lva0),
    Rva1 = set_color(E, Color, Rva0),
    #edge{vs=Va,ve=Vb,rtpr=Rp,ltpr=Lp} = array:get(E, Etab),
    {Lva2,Rva2} = set_edge_color_2(Rp, Va, Color, Etab, Lva1, Rva1),
    {Lva,Rva} = set_edge_color_2(Lp, Vb, Color, Etab, Lva2, Rva2),
    We#we{lv=Lva,rv=Rva}.

set_edge_color_2(E, V, Color, Etab, Lva, Rva) ->
    case array:get(E, Etab) of
	#edge{vs=V} ->
	    {set_color(E, Color, Lva),Rva};
	#edge{ve=V} ->
	    {Lva,set_color(E, Color, Rva)}
    end.

set_face_color_1(F, Color, #we{lv=Lva0,rv=Rva0}=We) ->
    {Lva,Rva} = wings_face:fold(
		  fun(_V, Edge, Rec, {Lv0,Rv0}) ->
			  case Rec of
			      #edge{lf=F} ->
				  Lv = set_color(Edge, Color, Lv0),
				  {Lv,Rv0};
			      #edge{rf=F} ->
				  Rv = set_color(Edge, Color, Rv0),
				  {Lv0,Rv}
			  end
		  end, {Lva0,Rva0}, F, We),
    We#we{lv=Lva,rv=Rva}.

any_uvs_1(none) -> false;
any_uvs_1(VaTab) ->
    try
	array:sparse_foldl(fun(_, [_|none], _) -> false;
			      (_, [_|_], _) -> throw(true)
			   end, [], VaTab)
    catch
	throw:Res ->
	    Res
    end.

any_colors_1(none) -> false;
any_colors_1(VaTab) ->
    try
	array:sparse_foldl(fun(_, [none|_], _) -> false;
			      (_, [_|_], _) -> throw(true)
			   end, [], VaTab)
    catch
	throw:Res ->
	    Res
    end.

face_attr(LastEdge, _, _, _, _, LastEdge, Acc) when Acc =/= [] -> Acc;
face_attr(Edge, Etab, Lva, Rva, Face, LastEdge, Acc) ->
    case array:get(Edge, Etab) of
	#edge{lf=Face,ltsu=NextEdge} ->
	    Info = aget(Edge, Lva),
	    face_attr(NextEdge, Etab, Lva, Rva, Face, LastEdge, [Info|Acc]);
	#edge{rf=Face,rtsu=NextEdge} ->
	    Info = aget(Edge, Rva),
	    face_attr(NextEdge, Etab, Lva, Rva, Face, LastEdge, [Info|Acc])
    end.

face_attr_uv(LastEdge, _, _, _, _, LastEdge, Acc) when Acc =/= [] -> Acc;
face_attr_uv(Edge, Etab, Lva, Rva, Face, LastEdge, Acc) ->
    case array:get(Edge, Etab) of
	#edge{lf=Face,ltsu=NextEdge} ->
	    Info = case aget(Edge, Lva) of
		       none -> none;
		       [_|UV] -> UV
		   end,
	    face_attr_uv(NextEdge, Etab, Lva, Rva, Face, LastEdge, [Info|Acc]);
	#edge{rf=Face,rtsu=NextEdge} ->
	    Info = case aget(Edge, Rva) of
		       none -> none;
		       [_|UV] -> UV
		   end,
	    face_attr_uv(NextEdge, Etab, Lva, Rva, Face, LastEdge, [Info|Acc])
    end.

face_attr_color_uv(LastEdge, _, _, _, _, LastEdge, Acc) when Acc =/= [] -> Acc;
face_attr_color_uv(Edge, Etab, Lva, Rva, Face, LastEdge, Acc) ->
    case array:get(Edge, Etab) of
	#edge{lf=Face,ltsu=NextEdge} ->
	    Info = case aget(Edge, Lva) of
		       none -> [none|none];
		       [_|_]=ColUV -> ColUV
		   end,
	    face_attr_color_uv(NextEdge, Etab, Lva, Rva, Face, LastEdge, [Info|Acc]);
	#edge{rf=Face,rtsu=NextEdge} ->
	    Info = case aget(Edge, Rva) of
		       none -> [none|none];
		       [_|_]=ColUV -> ColUV
		   end,
	    face_attr_color_uv(NextEdge, Etab, Lva, Rva, Face, LastEdge, [Info|Acc])
    end.

face_attr_color(LastEdge, _, _, _, _, LastEdge, Acc) when Acc =/= [] -> Acc;
face_attr_color(Edge, Etab, Lva, Rva, Face, LastEdge, Acc) ->
    case array:get(Edge, Etab) of
	#edge{lf=Face,ltsu=NextEdge} ->
	    Info = case aget(Edge, Lva) of
		       none -> none;
		       [Color|_] -> Color
		   end,
	    face_attr_color(NextEdge, Etab, Lva, Rva, Face, LastEdge, [Info|Acc]);
	#edge{rf=Face,rtsu=NextEdge} ->
	    Info = case aget(Edge, Rva) of
		       none -> none;
		       [Color|_] -> Color
		   end,
	    face_attr_color(NextEdge, Etab, Lva, Rva, Face, LastEdge, [Info|Acc])
    end.

face_vtx_attr_uv(LastEdge, _, _, _, LastEdge, Acc) when Acc =/= [] -> Acc;
face_vtx_attr_uv(Edge, Etab, Face, {Lva,Rva}=Tabs, LastEdge, Acc) ->
    case array:get(Edge, Etab) of
	#edge{vs=V,lf=Face,ltsu=NextEdge} ->
	    Info = case aget(Edge, Lva) of
		       none -> none;
		       [_|UV] -> UV
		   end,
	    face_vtx_attr_uv(NextEdge, Etab, Face, Tabs, LastEdge, [[V|Info]|Acc]);
	#edge{ve=V,rf=Face,rtsu=NextEdge} ->
	    Info = case aget(Edge, Rva) of
		       none -> none;
		       [_|UV] -> UV
		   end,
	    face_vtx_attr_uv(NextEdge, Etab, Face, Tabs, LastEdge, [[V|Info]|Acc])
    end.

face_vtx_attr_color(LastEdge, _, _, _, LastEdge, Acc) when Acc =/= [] -> Acc;
face_vtx_attr_color(Edge, Etab, Face, {Lva,Rva}=Tabs, LastEdge, Acc) ->
    case array:get(Edge, Etab) of
	#edge{vs=V,lf=Face,ltsu=NextEdge} ->
	    Info = case aget(Edge, Lva) of
		       none -> none;
		       [Color|_] -> Color
		   end,
	    face_vtx_attr_color(NextEdge, Etab, Face, Tabs,
				LastEdge, [[V|Info]|Acc]);
	#edge{ve=V,rf=Face,rtsu=NextEdge} ->
	    Info = case aget(Edge, Rva) of
		       none -> none;
		       [Color|_] -> Color
		   end,
	    face_vtx_attr_color(NextEdge, Etab, Face, Tabs,
				LastEdge, [[V|Info]|Acc])
    end.

face_pos_attr_uv(LastEdge, _, _, _, LastEdge, Vs, Info)
  when Vs =/= [] -> {Vs,Info};
face_pos_attr_uv(Edge, Etab, {Vtab,Lva,Rva}=Tabs, Face, LastEdge, Vs, InfoAcc) ->
    case array:get(Edge, Etab) of
	#edge{vs=V,lf=Face,ltsu=NextEdge} ->
	    Pos = array:get(V, Vtab),
	    Info = case aget(Edge, Lva) of
		       none -> none;
		       [_|UV] -> UV
		   end,
	    face_pos_attr_uv(NextEdge, Etab, Tabs, Face, LastEdge,
			     [Pos|Vs], [Info|InfoAcc]);
	#edge{ve=V,rtsu=NextEdge} ->
	    Pos = array:get(V, Vtab),
	    Info = case aget(Edge, Rva) of
		       none -> none;
		       [_|UV] -> UV
		   end,
	    face_pos_attr_uv(NextEdge, Etab, Tabs, Face, LastEdge,
			     [Pos|Vs], [Info|InfoAcc])
    end.

face_pos_attr_color(LastEdge, _, _, _, LastEdge, Vs, Info)
  when Vs =/= [] -> {Vs,Info};
face_pos_attr_color(Edge, Etab, {Vtab,Lva,Rva}=Tabs, Face, LastEdge, Vs, InfoAcc) ->
    case array:get(Edge, Etab) of
	#edge{vs=V,lf=Face,ltsu=NextEdge} ->
	    Pos = array:get(V, Vtab),
	    Info = case aget(Edge, Lva) of
		       none -> none;
		       [Col|_] -> Col
		   end,
	    face_pos_attr_color(NextEdge, Etab, Tabs, Face, LastEdge,
				[Pos|Vs], [Info|InfoAcc]);
	#edge{ve=V,rtsu=NextEdge} ->
	    Pos = array:get(V, Vtab),
	    Info = case aget(Edge, Rva) of
		       none -> none;
		       [Col|_] -> Col
		   end,
	    face_pos_attr_color(NextEdge, Etab, Tabs, Face, LastEdge,
				[Pos|Vs], [Info|InfoAcc])
    end.

face_pos_attr_col_uv(LastEdge, _, _, _, LastEdge, Vs, Info)
  when Vs =/= [] -> {Vs,Info};
face_pos_attr_col_uv(Edge, Etab, {Vtab,Lva,Rva}=Tabs, Face,
		     LastEdge, Vs, InfoAcc) ->
    case array:get(Edge, Etab) of
	#edge{vs=V,lf=Face,ltsu=NextEdge} ->
	    Pos = array:get(V, Vtab),
	    Info = case aget(Edge, Lva) of
		       none -> [none|none];
		       [_|_]=Attr -> Attr
		   end,
	    face_pos_attr_col_uv(NextEdge, Etab, Tabs, Face, LastEdge,
				[Pos|Vs], [Info|InfoAcc]);
	#edge{ve=V,rtsu=NextEdge} ->
	    Pos = array:get(V, Vtab),
	    Info = case aget(Edge, Rva) of
		       none -> [none|none];
		       [_|_]=Attr -> Attr
		   end,
	    face_pos_attr_col_uv(NextEdge, Etab, Tabs, Face, LastEdge,
				 [Pos|Vs], [Info|InfoAcc])
    end.

fold_uv(_F, Acc, _Face, LastEdge, LastEdge, _Tabs, done) -> Acc;
fold_uv(F, Acc0, Face, Edge, LastEdge, {Etab,Lva,Rva}=Tabs, _) ->
    Acc = case array:get(Edge, Etab) of
	      #edge{vs=V,lf=Face,ltsu=NextEdge} ->
		  Info = case aget(Edge, Lva) of
			     none -> none;
			     [_|UV] -> UV
			 end,
		  F(V, Info, Acc0);
	      #edge{ve=V,rf=Face,rtsu=NextEdge} ->
		  Info = case aget(Edge, Rva) of
			     none -> none;
			     [_|UV] -> UV
			 end,
		  F(V, Info, Acc0)
	  end,
    fold_uv(F, Acc, Face, NextEdge, LastEdge, Tabs, done).

fold_color(_F, Acc, _Face, LastEdge, LastEdge, _Tabs, done) -> Acc;
fold_color(F, Acc0, Face, Edge, LastEdge, {Etab,Lva,Rva}=Tabs, _) ->
    Acc = case array:get(Edge, Etab) of
	      #edge{vs=V,lf=Face,ltsu=NextEdge} ->
		  Info = case aget(Edge, Lva) of
			     none -> none;
			     [Col|_] -> Col
			 end,
		  F(V, Info, Acc0);
	      #edge{ve=V,rf=Face,rtsu=NextEdge} ->
		  Info = case aget(Edge, Rva) of
			     none -> none;
			     [Col|_] -> Col
			 end,
		  F(V, Info, Acc0)
	  end,
    fold_color(F, Acc, Face, NextEdge, LastEdge, Tabs, done).

all_1(Sz, #we{lv=Lva,rv=Rva}) ->
    Get = fun(_, [C|UV], Acc) -> [C,UV|Acc] end,
    Cuvs0 = afoldl(Get, [], Lva),
    Cuvs1 = afoldl(Get, Cuvs0, Rva),
    Cuvs = [E || E <- Cuvs1, tuple_size(E) =:= Sz],
    ordsets:from_list(Cuvs).

set_edge_uvs_1([{Edge,LeftUV,RightUV}|T], Lva0, Rva0) ->
    Lva = set_uv(Edge, LeftUV, Lva0),
    Rva = set_uv(Edge, RightUV, Rva0),
    set_edge_uvs_1(T, Lva, Rva);
set_edge_uvs_1([], Lva, Rva) -> {Lva,Rva}.

set_edge_colors_1([{Edge,LeftUV,RightUV}|T], Lva0, Rva0) ->
    Lva = set_color(Edge, LeftUV, Lva0),
    Rva = set_color(Edge, RightUV, Rva0),
    set_edge_colors_1(T, Lva, Rva);
set_edge_colors_1([], Lva, Rva) -> {Lva,Rva}.

set_edge_attrs_1([{Edge,LeftUV,RightUV,LeftVC,RightVC}|T], Lva0, Rva0) ->
    Lva1 = set_uv(Edge, LeftUV, Lva0),
    Lva = set_color(Edge, LeftVC, Lva1),
    Rva1 = set_uv(Edge, RightUV, Rva0),
    Rva = set_color(Edge, RightVC, Rva1),
    set_edge_attrs_1(T, Lva, Rva);
set_edge_attrs_1([], Lva, Rva) -> {Lva,Rva}.

set_color(Edge, Color, Tab) ->
    case aget(Edge, Tab) of
	none -> aset(Edge, [Color|none], Tab);
	[Color|_] -> Tab;
	[_|UV] -> aset(Edge, [Color|UV], Tab)
    end.

set_uv(Edge, UV, Tab) ->
    Attr = case aget(Edge, Tab) of
	       none -> [none|UV];
	       [Color|_] -> [Color|UV]
	   end,
    aset(Edge, Attr, Tab).

blend_color(Edge, Color, Tab) ->
    case aget(Edge, Tab) of
        none -> aset(Edge, [Color|none], Tab);
        [Color|_] -> Tab;
        [OldColor|UV] -> aset(Edge, [wings_color:blend(OldColor,Color)|UV], Tab)
    end.

mix(_, none, _) -> none;
mix(_, [_|_], none) -> none;
mix(W, [Col1|UV1], [Col2|UV2]) ->
    [wings_color:mix(W, Col1, Col2)|wings_color:mix(W, UV1, UV2)].

average(L) ->
    {A0,B0} = average_1(L, [], []),
    case {wings_color:average(A0),wings_color:average(B0)} of
	{none,none} -> none;
	{A,B} -> [A|B]
    end.

average_1([none|T], _, _) ->
    average_1(T, [none], [none]);
average_1([[Col|UV]|T], A, B) ->
    average_1(T, [Col|A], [UV|B]);
average_1([], A, B) -> {A,B}.

remove_1(F, #we{lv=Lva0,rv=Rva0,es=Etab}=We) when is_function(F, 2) ->
    Lva1 = amap(F, Lva0),
    Lva = gc_1(Lva1, Etab),
    Rva1 = amap(F, Rva0),
    Rva = gc_1(Rva1, Etab),
    We#we{lv=Lva,rv=Rva}.

renumber_1(_, none) -> none;
renumber_1(Update, VaTab0) ->
    VaTab = array:sparse_foldl(Update, [], VaTab0),
    array:from_orddict(sort(VaTab), none).

merge_1([#we{lv=Lva,rv=Rva}|Wes], LvaAcc0, RvaAcc0) ->
    LvaAcc = merge_2(Lva, LvaAcc0),
    RvaAcc = merge_2(Rva, RvaAcc0),
    merge_1(Wes, LvaAcc, RvaAcc);
merge_1([], LvaAcc, RvaAcc) ->
    {merge_3(LvaAcc),merge_3(RvaAcc)}.

merge_2(none, Acc) -> Acc;
merge_2(VaTab, Acc) -> [array:sparse_to_orddict(VaTab)|Acc].

merge_3(Lists) ->
    case lists:merge(Lists) of
	[] -> none;
	VaTab -> array:from_orddict(VaTab, none)
    end.

gc_1(none, _Etab) ->
    none;
gc_1(VaTab0, Etab) ->
    gc_2(array:sparse_to_orddict(VaTab0), Etab, []).

gc_2([{E,_}=H|T], Etab, Acc) ->
    case array:get(E, Etab) of
	undefined -> gc_2(T, Etab, Acc);
	_ -> gc_2(T, Etab, [H|Acc])
    end;
gc_2([], _, []) ->
    none;
gc_2([], _, Acc) ->
    array:from_orddict(reverse(Acc), none).

aset(_, none, none) -> none;
aset(K, V, none) -> array:set(K, V, array:new({default,none}));
aset(K, V, A) -> array:set(K, V, A).

areset(_, none) -> none;
areset(K, A) -> array:reset(K, A).

aget(_, none) -> none;
aget(K, A) -> array:get(K, A).

afoldl(_, Acc, none) -> Acc;
afoldl(Fun, Acc, VaTab) -> array:sparse_foldl(Fun, Acc, VaTab).

amap(_Fun, none) -> none;
amap(Fun, VaTab) -> array:sparse_map(Fun, VaTab).

%%%
%%% Keeping the UV coordinates when vertices move.
%%%
%%% UV coordinates are stored per face corner. When a vertex V is moved
%%% by the displacement DP, each corner of V gets the UV that the original
%%% mapping of a face at V assigns to the new position, so the texture
%%% stays attached to the surface.
%%%
%%% For a corner in face F, let E1 and E2 be the vectors from V to its
%%% two neighbors in F, and DU1 and DU2 the UV differences between those
%%% neighbors and V. DP is written as DP = A*E1 + B*E2 (least squares
%%% when DP is not in the plane of F) and the UV displacement is
%%% A*DU1 + B*DU2. When DP follows an edge of F, this is the linear
%%% interpolation along that edge. Values of A and B outside of [0,1]
%%% extrapolate the mapping.
%%%
%%% Corners of V that share the same UV (no seam between them) are
%%% moved together, using the corner of the class that best fits DP,
%%% so the continuity of the mapping is kept.
%%%

%% uv_move_data(Vs, We) -> MoveData
%%  MoveData = [{V,[Class]}]
%%  Class = [Corner]
%%  Corner = {Edge,Side,Color,UV,Wedge}
%%  Wedge = none | {E1,E2,Ka,Kb,DU1,DU2}
%%  Collects, from the original We, what is needed to recompute the UV
%%  coordinates of the corners of each vertex in Vs.
-spec uv_move_data([vertex_num()], #we{}) -> list().
uv_move_data(Vs, We) ->
    [{V,uv_move_classes(V, We)} || V <- Vs].

%% uv_move(MoveData, DPFun, We) -> We
%%  DPFun(V) -> {Dx,Dy,Dz}
%%  Sets the UV coordinates of the corners of every vertex in MoveData
%%  as if the vertex was moved by DPFun(V) from the position it had
%%  when MoveData was collected. The result only depends on MoveData
%%  and DPFun (not on the current UV coordinates of We), so it can be
%%  called repeatedly, for instance while dragging. A displacement
%%  of zero restores the original UV coordinates.
-spec uv_move(list(), fun((vertex_num()) -> {float(),float(),float()}),
	      #we{}) -> #we{}.
uv_move(MoveData, DPFun, We) ->
    lists:foldl(fun({V,Classes}, W) ->
			DP = DPFun(V),
			lists:foldl(fun(Class, W0) ->
					    uv_move_class(Class, DP, W0)
				    end, W, Classes)
		end, We, MoveData).

uv_move_classes(V, #we{es=Etab,vp=Vtab}=We) ->
    Pos = array:get(V, Vtab),
    %% The corner of V in a face is stored on the edge of that face that
    %% starts at V (left face) or ends at V (right face). Note that the face
    %% given by wings_vertex:fold/4 is not necessarily that face.
    Fun = fun(Edge, _, Rec, Acc) ->
		  {Side,OtherEdge,Face} =
		      case Rec of
			  #edge{vs=V,ltsu=LS,lf=LF} -> {left,LS,LF};
			  #edge{ve=V,rtsu=RS,rf=RF} -> {right,RS,RF}
		      end,
		  case edge_attrs(Edge, Side, We) of
		      [Col|{_,_}=UV] ->
			  Na = wings_vertex:other(V, Rec),
			  Nb = wings_vertex:other(V, array:get(OtherEdge, Etab)),
			  Wedge = uv_move_wedge(Pos, UV, Na, Nb, Face, We),
			  [{Edge,Side,Col,UV,Wedge}|Acc];
		      _ ->
			  Acc
		  end
	  end,
    uv_move_group(wings_vertex:fold(Fun, [], V, We), []).

uv_move_wedge(Pos, {U0,V0}, Na, Nb, Face, #we{vp=Vtab}=We) ->
    case {attr(uv, vtx_attrs(Na, Face, We)),
	  attr(uv, vtx_attrs(Nb, Face, We))} of
	{{Ua,Va},{Ub,Vb}} ->
	    E1 = e3d_vec:sub(array:get(Na, Vtab), Pos),
	    E2 = e3d_vec:sub(array:get(Nb, Vtab), Pos),
	    G11 = e3d_vec:dot(E1, E1), G22 = e3d_vec:dot(E2, E2),
	    G12 = e3d_vec:dot(E1, E2),
	    Det = G11*G22 - G12*G12,
	    if
		Det =< 1.0e-9*G11*G22 ->	%Degenerate (collinear) corner.
		    none;
		true ->
		    Ka = e3d_vec:mul(e3d_vec:sub(e3d_vec:mul(E1, G22),
						 e3d_vec:mul(E2, G12)), 1/Det),
		    Kb = e3d_vec:mul(e3d_vec:sub(e3d_vec:mul(E2, G11),
						 e3d_vec:mul(E1, G12)), 1/Det),
		    {E1,E2,Ka,Kb,{Ua-U0,Va-V0},{Ub-U0,Vb-V0}}
	    end;
	_ ->
	    none
    end.

%% Group the corners that have the same UV.
uv_move_group([{_,_,_,UV,_}=Corner|Cs], Classes) ->
    {Same,Other} = lists:partition(fun([{_,_,_,UV0,_}|_]) ->
					   uv_move_same(UV, UV0)
				   end, Classes),
    uv_move_group(Cs, [[Corner|lists:append(Same)]|Other]);
uv_move_group([], Classes) -> Classes.

uv_move_same({U1,V1}, {U2,V2}) ->
    abs(U1-U2) < 1.0e-6 andalso abs(V1-V2) < 1.0e-6.

uv_move_class(Class, DP, We) ->
    {DU,DV} = uv_move_delta(Class, DP),
    lists:foldl(fun({Edge,Side,Col,{U,V},_}, W) ->
			set_edge_attrs(Edge, Side, [Col|{U+DU,V+DV}], W)
		end, We, Class).

%% Use the corner whose face fits DP best: smallest distance from DP to
%% the plane of the face, preferring faces that contain DP in their wedge.
uv_move_delta(Class, DP) ->
    Limit = 1.0e-3*e3d_vec:len(DP),
    Cands = [uv_move_cand(Wedge, DP, Limit) ||
		{_,_,_,_,Wedge} <- Class, Wedge =/= none],
    case Cands of
	[] -> {0.0,0.0};
	_ -> element(2, lists:min(Cands))
    end.

uv_move_cand({E1,E2,Ka,Kb,{U1,V1},{U2,V2}}, DP, Limit) ->
    A = e3d_vec:dot(DP, Ka),
    B = e3d_vec:dot(DP, Kb),
    Res = e3d_vec:len(e3d_vec:sub(DP, e3d_vec:add(e3d_vec:mul(E1, A),
						  e3d_vec:mul(E2, B)))),
    Score = if
		A >= -1.0e-6, B >= -1.0e-6 -> Res;
		true -> Res + Limit
	    end,
    {Score,{A*U1+B*U2,A*V1+B*V2}}.

%% corners(V, We) -> [{Edge,Side,Face,Attr}]
%%  All the corners of vertex V, also those without attributes. A corner is
%%  stored on the edge of its face that starts at V (Side = left, the face
%%  is the left face of Edge) or ends at V (Side = right, the face is the
%%  right face of Edge). Attr is what edge_attrs/3 returns for Edge and Side.
-spec corners(vertex_num(), #we{}) ->
	  [{edge_num(),'left'|'right',face_num(),all_attributes()|list()}].
corners(V, We) ->
    Fun = fun(Edge, _, Rec, Acc) ->
		  {Side,Face} =
		      case Rec of
			  #edge{vs=V,lf=LF} -> {left,LF};
			  #edge{ve=V,rf=RF} -> {right,RF}
		      end,
		  [{Edge,Side,Face,edge_attrs(Edge, Side, We)}|Acc]
	  end,
    wings_vertex:fold(Fun, [], V, We).

%% uv_wedge(V, Face, We) -> Wedge | none
%%  The wedge (see uv_move_data/2) of the corner of vertex V in Face.
%%  It is none if the corner has no UV coordinates or is degenerate.
-spec uv_wedge(vertex_num(), face_num(), #we{}) -> tuple() | 'none'.
uv_wedge(V, Face, #we{es=Etab,vp=Vtab}=We) ->
    Pos = array:get(V, Vtab),
    Fun = fun(Edge, _, Rec, Acc) ->
		  {Side,OtherEdge,F} =
		      case Rec of
			  #edge{vs=V,ltsu=LS,lf=LF} -> {left,LS,LF};
			  #edge{ve=V,rtsu=RS,rf=RF} -> {right,RS,RF}
		      end,
		  case F =:= Face of
		      false ->
			  Acc;
		      true ->
			  case edge_attrs(Edge, Side, We) of
			      [_|{_,_}=UV] ->
				  Na = wings_vertex:other(V, Rec),
				  Nb = wings_vertex:other(V, array:get(OtherEdge, Etab)),
				  uv_move_wedge(Pos, UV, Na, Nb, Face, We);
			      _ ->
				  Acc
			  end
		  end
	  end,
    wings_vertex:fold(Fun, none, V, We).

%% uv_wedge_delta(Wedge, DP) -> {DU,DV}
%%  The change of UV for a displacement DP of the vertex of the wedge.
-spec uv_wedge_delta(tuple() | 'none', {float(),float(),float()}) ->
	  {float(),float()}.
uv_wedge_delta(none, _) ->
    {0.0,0.0};
uv_wedge_delta({_,_,Ka,Kb,{U1,V1},{U2,V2}}, DP) ->
    A = e3d_vec:dot(DP, Ka),
    B = e3d_vec:dot(DP, Kb),
    {A*U1+B*U2,A*V1+B*V2}.

%% uv_class(V, Face, We) -> {UV,[{Edge,Side,Color}]} | none
%%  The corner of vertex V in Face and the other corners of V that have
%%  the same UV coordinates, i.e. the corners that follow the corner of
%%  Face when the texture is moved. It is none if the corner of Face
%%  has no UV coordinates.
-spec uv_class(vertex_num(), face_num(), #we{}) ->
		      {{float(),float()},[{edge_num(),side(),term()}]} | 'none'.
uv_class(V, Face, We) ->
    Cs = corners(V, We),
    case lists:keyfind(Face, 3, Cs) of
	{_,_,_,[_|{U,W}]} ->
	    {{U,W},[{Edge,Side,uv_class_color(Attr)} ||
		       {Edge,Side,_,[_|{U1,W1}]=Attr} <- Cs,
		       abs(U1-U) < 1.0e-6, abs(W1-W) < 1.0e-6]};
	_ ->
	    none
    end.

uv_class_color([Col|_]) -> Col;
uv_class_color(_) -> none.

%% uv_set(Corners, UV, We) -> We
%%  Sets the UV coordinates of corners given as in uv_class/3.
-spec uv_set([{edge_num(),side(),term()}], {float(),float()}, #we{}) -> #we{}.
uv_set(Corners, UV, We) ->
    lists:foldl(fun({Edge,Side,Col}, W) ->
			set_edge_attrs(Edge, Side, [Col|UV], W)
		end, We, Corners).
