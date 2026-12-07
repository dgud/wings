%%
%%  wings_vbo.erl --
%%
%%     Utilities for handling Vertex Buffer Objects.
%%
%%  Copyright (c) 2015 Bjorn Gustavsson
%%
%%  See the file "license.terms" for information on usage and redistribution
%%  of this file, and for a DISCLAIMER OF ALL WARRANTIES.
%%
%%     $Id$
%%

-module(wings_vbo).
-export([draw/2,draw/3,new/2,new/3, delete/1]).

-export_type([vbo/0, layout/0, data/0]).

-define(NEED_OPENGL, 1).
-include("wings.hrl").

%% One attribute in a vertex buffer.
-type buf_type() :: vertex | vertex2d | normal | tangent | color | uv
                  | {tex, Unit::non_neg_integer(), Size::pos_integer()}.
%% The attributes per vertex, interleaved in this order, or (with a
%% 'dynamic' draw function) precomputed {Type, Stride, Offset} buffers.
-type layout() :: [buf_type()]
                | {predefined, [{buf_type(), non_neg_integer(), non_neg_integer()}]}.
%% Vertex data: 32-bit floats, or tuples converted according to the layout.
-type data() :: binary()
              | [{number(),number()} | {number(),number(),number()}
                 | {number(),number(),number(),number()}].
%% Called with the render state when the buffer is drawn.
-type draw_fun() :: fun((RS::map()) -> term()).
%% A created buffer: a display list entry for wings_dl.
-type vbo() :: {call, fun(), {vbo, non_neg_integer()}}.

-spec new(draw_fun(), data()) -> vbo().
new(Draw, Data) ->
    new(Draw, Data, [vertex]).

-spec new(draw_fun() | dynamic, data(), layout()) -> vbo().
new(Draw, Data0, Layout) when is_list(Data0) ->
    Data = make_bin(Data0, Layout),
    new(Draw, Data, Layout);
new(Draw, Data, Layout) when is_binary(Data) ->
    [Vbo] = gl:genBuffers(1),
    gl:bindBuffer(?GL_ARRAY_BUFFER, Vbo),
    gl:bufferData(?GL_ARRAY_BUFFER, byte_size(Data), Data, ?GL_STATIC_DRAW),
    gl:bindBuffer(?GL_ARRAY_BUFFER, 0),
    D = parse_layout(Layout, Vbo, Draw),
    {call,D,{vbo,Vbo}}.

%% Draw the data once, with a temporary buffer.
-spec draw(draw_fun(), data()) -> ok.
draw(Draw, Data) ->
    draw(Draw, Data, [vertex]).

-spec draw(draw_fun(), data(), layout()) -> ok.
draw(Draw0, Data0, Layout) when is_list(Data0) ->
    Data = make_bin(Data0, Layout),
    draw(Draw0, Data, Layout);
draw(Draw0, Data, Layout) ->
    [Vbo] = Buffers = gl:genBuffers(1),
    gl:bindBuffer(?GL_ARRAY_BUFFER, Vbo),
    gl:bufferData(?GL_ARRAY_BUFFER, byte_size(Data), Data, ?GL_STATIC_DRAW),
    Draw = parse_layout(Layout, Vbo, Draw0),
    _ = Draw(#{}),
    gl:deleteBuffers(Buffers),
    ok.

-spec delete({vbo, non_neg_integer()} | vbo()) -> ok.
delete({vbo, Vbo}) ->
    gl:deleteBuffers([Vbo]);
delete({call,_D,{vbo,Vbo}}) ->
    gl:deleteBuffers([Vbo]).

parse_layout([vertex], Vbo, Draw) ->
    fun(RS0) ->
	    gl:bindBuffer(?GL_ARRAY_BUFFER, Vbo),
	    gl:vertexPointer(3, ?GL_FLOAT, 0, 0),
	    gl:enableClientState(?GL_VERTEX_ARRAY),
	    RS = Draw(RS0),
	    gl:bindBuffer(?GL_ARRAY_BUFFER, 0),
	    gl:disableClientState(?GL_VERTEX_ARRAY),
            RS
    end;
parse_layout({predefined, Bufs}, Vbo, dynamic) ->
    fun(Draw, RS0) ->
	    gl:bindBuffer(?GL_ARRAY_BUFFER, Vbo),
	    enable_buffers(Bufs),
	    RS = Draw(RS0),
	    gl:bindBuffer(?GL_ARRAY_BUFFER, 0),
	    disable_buffers(Bufs),
            RS
    end;
parse_layout(Layout, Vbo, Draw) ->
    Stride = case Layout of
		 [_] -> 0;
		 _ -> lists:sum([fsize(L) || L <- Layout])
	     end,
    Bufs = parse_layout_1(Layout, Stride, 0),
    fun(RS0) ->
	    gl:bindBuffer(?GL_ARRAY_BUFFER, Vbo),
	    enable_buffers(Bufs),
	    RS = Draw(RS0),
	    gl:bindBuffer(?GL_ARRAY_BUFFER, 0),
	    disable_buffers(Bufs),
            RS
    end.

parse_layout_1([Type|T], Stride, Addr) ->
    Buf = {Type,Stride,Addr},
    [Buf|parse_layout_1(T, Stride, Addr+fsize(Type))];
parse_layout_1([], _, _) -> [].

make_bin(List, Layout) ->
    make_bin(List, Layout, Layout, <<>>).

make_bin([{A,B}|T], [Two|L], Layout, Bin)
  when Two =:= vertex2d; Two =:= uv ->
    make_bin(T, L, Layout, <<Bin/binary, A:?F32,B:?F32>>);
make_bin([{A,B,C}|T], [_|L], Layout, Bin) ->
    make_bin(T, L, Layout, <<Bin/binary, A:?F32,B:?F32,C:?F32>>);
make_bin([{A,B,C,D}|T], [_|L], Layout, Bin) ->
    make_bin(T, L, Layout, <<Bin/binary, A:?F32,B:?F32,C:?F32,D:?F32>>);
make_bin([], [], _, Bin) ->
    Bin;
make_bin(T, [], Layout, Bin) ->
    make_bin(T, Layout, Layout, Bin).

fsize(vertex) -> 3*4;
fsize(vertex2d) -> 2*4;
fsize(normal) -> 3*4;
fsize(tangent) -> 4*4;
fsize(color) -> 3*4;
fsize(uv) -> 2*4;
fsize({tex,_,Size}) -> Size*4.

type(vertex) -> ?GL_VERTEX_ARRAY;
type(vertex2d) -> ?GL_VERTEX_ARRAY;
type(color) -> ?GL_COLOR_ARRAY;
type(normal) -> ?GL_NORMAL_ARRAY;

type(uv) -> ?GL_TEXTURE_COORD_ARRAY;
type({tex,Which,_}) ->
    gl:clientActiveTexture(?GL_TEXTURE0+Which),
    ?GL_TEXTURE_COORD_ARRAY.

enable(tangent) ->
    gl:enableVertexAttribArray(?TANGENT_ATTR);
enable(Type) ->
    gl:enableClientState(type(Type)).

enable_buffers([{Type,Stride,Addr}|T]) ->
    case Type of
	vertex -> gl:vertexPointer(3, ?GL_FLOAT, Stride, Addr);
        color  -> gl:colorPointer(3, ?GL_FLOAT, Stride, Addr);
        normal -> gl:normalPointer(?GL_FLOAT, Stride, Addr);
        uv     -> gl:texCoordPointer(2, ?GL_FLOAT, Stride, Addr);
        vertex2d -> gl:vertexPointer(2, ?GL_FLOAT, Stride, Addr);
        tangent -> gl:vertexAttribPointer(?TANGENT_ATTR, 4, ?GL_FLOAT,
                                          ?GL_FALSE, Stride, Addr);
        {tex,Which,Size} ->
            gl:clientActiveTexture(?GL_TEXTURE0+Which),
            gl:texCoordPointer(Size, ?GL_FLOAT, Stride, Addr),
            gl:clientActiveTexture(?GL_TEXTURE0)
    end,
    enable(Type),
    enable_buffers(T);
enable_buffers([]) -> ok.

disable(tangent) ->
    gl:disableVertexAttribArray(?TANGENT_ATTR);
disable(Type) ->
    gl:disableClientState(type(Type)).

disable_buffers([{Type,_,_}|T]) ->
    disable(Type),
    disable_buffers(T);
disable_buffers([]) ->
    gl:clientActiveTexture(?GL_TEXTURE0),
    ok.
