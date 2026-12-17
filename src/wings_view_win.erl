%%
%%  wings_view_win.erl --
%%
%%     View window.
%%
%%  Copyright (c) 2016 Dan Gudmundsson
%%                2026 Micheus Vieira (matcap feature)
%%  See the file "license.terms" for information on usage and redistribution
%%  of this file, and for a DISCLAIMER OF ALL WARRANTIES.
%%
%%

-module(wings_view_win).
-export([window/1,window/4,update/1]).

-export([init/1,
	 handle_call/3, handle_cast/2,
	 handle_event/2, % handle_sync_event/3,
	 handle_info/2, % code_change/3,
         terminate/2
	]).

-define(NEED_ESDL, true).
-include("wings.hrl").
-include_lib("wings/e3d/e3d_image.hrl").

-define(MATCAP_LIGHT, 1003).
-define(CAM_LIGHT, 1010).
-define(CAM_POSX, 1013).
-define(CAM_POSY, 1014).
-define(CAM_COL,  1015).
-define(CAM_EXP_SLIDER, 1020).
-define(CAM_BG, 1021).
-define(CAM_BG_SLIDER, 1022).
-define(CAM_BG_IMAGE, 1023).
-define(CAM_BG_ROTATE, 1024).
-define(SCENE_LIGHT, 1030).
-define(MATCAP_TEXTURE, 1040).
-define(MATCAP_ROTATE, 1041).
-define(MATCAP_USE_MATERIAL, 1042).
-define(MATCAP_ADJUST, 1043).  %% First id of the matcap adjust sliders
-define(MATCAP_RESET, 1050).
-define(MATCAP_SAVE, 1051).
-define(MATCAP_DEFAULT, 1052).

-define(AlignSz, 80).
-define(SPACER_SIZE, 8).

update(ChangedSetting) ->
    wings_wm:psend(?MODULE, ChangedSetting),
    ok.

window(St) ->
    case wings_wm:is_window(?MODULE) of
	true ->
	    wings_wm:raise(?MODULE),
	    keep;
	false ->
	    {DeskW, _DeskH} = wings_wm:top_size(),
	    W = 28*?CHAR_WIDTH,
	    Pos  = {DeskW-50, 0},
	    Size = {W, 550},
	    window(Pos, Size, [], St),
	    keep
    end.

window(Pos, Size, Ps0, St) ->
    Settings = get_init_state(St),
    {Frame,Ps} = wings_frame:make_win(title(), [{size, Size}, {pos, Pos}|Ps0]),
    Window = wings_sup:window(undefined, ?MODULE, [Frame, Ps, maps:to_list(Settings)]),
    Fs = [{display_data, geom_display_lists}|Ps],
    wings_wm:toplevel(?MODULE, Window, Fs, {push, change_state(Window, Settings)}),
    keep.

title() ->
    ?__(1,"View Settings").

get_init_state(#st{} = St) ->
    HaveSceneLight = have_scene_light(St),
    SceneLight = wings_pref:get_value(scene_lights, false),
    Light = use_light(HaveSceneLight, SceneLight),
    {CamX,CamY,_} = wings_pref:get_value(cl_lightpos),
    CamCol = wings_pref:get_value(cl_lightcol),
    Exposure = wings_pref:get_value(cam_exposure),
    #{have_scene_light => HaveSceneLight,
      light => Light,
      cam_pos_x => CamX,
      cam_pos_y => CamY,
      cam_col => CamCol,

      cam_exposure => Exposure,
      cam_bg => wings_pref:get_value(show_bg),
      cam_bg_blur => wings_pref:get_value(show_bg_blur),
      cam_bg_rotate => wings_pref:get_value(show_bg_rotate),
      cam_bg_image => wings_pref:get_value(bg_image),
      matcap_texture => wings_pref:get_value(matcap_texture),
      matcap_rotate => wings_pref:get_value(matcap_rotate),
      matcap_scale => wings_pref:get_value(matcap_scale),
      matcap_hue => wings_pref:get_value(matcap_hue),
      matcap_saturation => wings_pref:get_value(matcap_saturation),
      matcap_brightness => wings_pref:get_value(matcap_brightness),
      matcap_contrast => wings_pref:get_value(matcap_contrast),
      matcap_roughness => wings_pref:get_value(matcap_roughness),
      matcap_use_material => wings_pref:get_value(matcap_use_material)
     }.

have_scene_light(St) ->
    IsLight = fun(Obj) -> maps:is_key(light,Obj) andalso throw(true), Obj end,
    try
        wings_obj:map(IsLight,St),
        false
    catch true -> true
    end.

use_light(HaveSceneLight, SceneLight) ->
    LightId = wings_pref:get_value(number_of_lights),
    if SceneLight andalso HaveSceneLight -> scene_lights;
    true -> wings_shaders:shader_light(LightId)
    end.

changed_state(Key0, Val0, Window, State) ->
    case changed_state(Key0, Val0, State) of
        {true, {Key, Val} = Opt} ->
            wx_object:cast(Window, {update, Opt}),
            {replace, change_state(Window, State#{Key:=Val})};
        {false, _What} ->
            % ?dbg("Ignore: ~p~n",[_What]),
            keep
    end.

changed_state(number_of_lights, Val, #{light := Light0}) ->
    Light = case Val of
                1 -> camera_light;
                2 -> matcap_light
            end,
    {Light =/= Light0, {light, Light}};
changed_state(scene_lights, Bool, #{light:=Light0, have_scene_light:=HaveSceneLight}) ->
    Light = use_light(Bool, HaveSceneLight),
    {Light =/= Light0, {light, Light}};
changed_state(have_scene_light, Bool, #{have_scene_light:=HaveSceneLight}) ->
    {Bool =/= HaveSceneLight, {have_scene_light, Bool}};
changed_state(_Key, _Val, _State) ->
    {false, ignored}.

change_state(Window, State) ->
    fun(Ev) -> forward_event(Ev, Window, State) end.

%% Forward to view_window
forward_event({current_state, St}, Window, #{have_scene_light:=HaveSceneLight0}=State0) ->
    HaveSceneLight = have_scene_light(St),
    SceneLights = wings_pref:get_value(scene_lights, false),
    if HaveSceneLight=/=HaveSceneLight0 ->
        changed_state(have_scene_light, HaveSceneLight, Window, State0);
    SceneLights andalso HaveSceneLight ->
        changed_state(scene_lights, SceneLights, Window, State0);
    true ->
        LightId = wings_pref:get_value(number_of_lights),
        changed_state(number_of_lights, LightId, Window, State0)
    end;
forward_event({view,Key,Val}, Window, State) ->
    changed_state(Key, Val, Window, State);
%% Forward to wings
forward_event({apply, {Light, radio}, _}, _Window, #{light := Prev}) ->
    AnyEnabledLight = wings_light:any_enabled_lights(),
    case Light of
        Prev -> ignore;
        scene_lights when not AnyEnabledLight -> ignore;
        _ -> wings_wm:psend(geom, {action, {view, {light,Light}}})
    end,
    keep;

forward_event({apply, {camera_light, pos_x}, Val}, Window, #{cam_pos_y := PosY} = State) ->
    wings_pref:set_value(cl_lightpos, {Val/2.0, PosY, 0.0}),
    wings_status:message(?MODULE, io_lib:format(?__(20,"Camera light position: ~.2f, ~.2f"), [Val/2.0, PosY])),
    wings_wm:dirty(),
    change_state(Window, State#{cam_pos_x := Val/2.0});
forward_event({apply, {camera_light, pos_y}, Val}, Window, #{cam_pos_x := PosX} = State) ->
    wings_pref:set_value(cl_lightpos, {PosX, Val/2.0, 0.0}),
    wings_status:message(?MODULE, io_lib:format(?__(20,"Camera light position: ~.2f, ~.2f"), [PosX, Val/2.0])),
    wings_wm:dirty(),
    change_state(Window, State#{cam_pos_y := Val/2.0});
forward_event({apply, {camera_light, col}, Val}, Window, State) ->
    wings_pref:set_value(cl_lightcol, Val),
    wings_wm:dirty(),
    change_state(Window, State#{cam_col := Val});

forward_event({apply, {camera_opts, exp_slider}, Val}, Window, State) ->
    Exp = math:pow(2.0, Val / 3.0),
    wings_status:message(?MODULE, io_lib:format(?__(21,"Camera exposure: ~.2f"), [Exp])),
    wings_pref:set_value(cam_exposure, Exp),
    wings_wm:dirty(),
    change_state(Window, State#{cam_exposure := Exp});
forward_event({apply, {camera_opts, bg}, Bool}, Window, State) ->
    wings_pref:set_value(show_bg, Bool),
    wings_wm:dirty(),
    change_state(Window, State#{cam_bg := Bool});
forward_event({apply, {camera_opts, bg_slider}, Val}, Window, State) ->
    wings_pref:set_value(show_bg_blur, Val/100),
    wings_status:message(?MODULE, io_lib:format(?__(22,"Environment blur: ~.3f"), [Val/100])),
    wings_wm:dirty(),
    change_state(Window, State#{cam_bg_blur := Val});
forward_event({apply, {camera_opts, bg_rot_slider}, Val}, Window, State) ->
    wings_pref:set_value(show_bg_rotate, Val/200),
    wings_status:message(?MODULE, io_lib:format(?__(23,"Environment Rotate: ~.3f"), [Val/100])),
    wings_wm:dirty(),
    change_state(Window, State#{cam_bg_rotate := Val});
forward_event({apply, {camera_opts, bg_image}, Image}, Window, State) ->
    case wings_light:load_env_image(Image) of
        {file_error, Err} ->
            handle_error(file, Err, Image),
            keep;
        {cl_error, Err} ->
            handle_error(opencl, Err, Image),
            keep;
        ok ->
            wings_pref:set_value(bg_image, Image),
            wings_wm:dirty(),
            change_state(Window, State#{cam_bg_image := Image})
    end;
forward_event({apply, {matcap_light, matcap_texture}, Image}, Window, State) ->
    case wings_light:load_matcap_texture(Image) of
        {file_error, Err} ->
            handle_error(file, Err, Image),
            keep;
        ok ->
            matcap_changed(Image, Window, State)
    end;
forward_event({apply, {matcap_light, matcap_default}, _}, Window, State) ->
    case wings_light:load_default_matcap() of
        {file_error, Err} ->
            handle_error(file, Err, wings_pref:get_value(matcap_default)),
            keep;
        {ok, Image} ->
            PickerRef = wxWindow:findWindowById(?MATCAP_TEXTURE),
            Picker = wx:typeCast(PickerRef, wxFilePickerCtrl),
            wxFilePickerCtrl:setPath(Picker, Image),
            matcap_changed(Image, Window, State)
    end;
forward_event({apply, {matcap_light, matcap_rot_slider}, Val0}, Window, State) ->
    Val = float(Val0),
    wings_pref:set_value(matcap_rotate, Val),
    wings_status:message(?MODULE, io_lib:format(?__(24,"MatCap Rotate: ~.3f"), [Val])),
    wings_wm:dirty(),
    change_state(Window, State#{matcap_rotate := Val});
forward_event({apply, {matcap_light, matcap_reset}, _}, Window, State) ->
    State1 = reset_matcap_adjusts(State, matcap_color_keys()),
    wings_wm:dirty(),
    change_state(Window, State1);
forward_event({apply, {matcap_light, matcap_save}, _}, Window, State) ->
    save_matcap(Window, State);
forward_event({apply, {matcap_light, {adjust,Key}}, Val}, Window, State) ->
    {_,_,_,_,Label,_} = lists:keyfind(Key, 1, matcap_adjusts()),
    wings_status:message(?MODULE, io_lib:format(?__(25,"MatCap ~s ~p"), [Label, Val])),
    wings_pref:set_value(Key, Val),
    wings_wm:dirty(),
    change_state(Window, State#{Key := Val});
forward_event({apply, {matcap_light, matcap_use_material}, Val}, Window, State) ->
    wings_pref:set_value(matcap_use_material, Val),
    wings_wm:dirty(),
    change_state(Window, State#{matcap_use_material := Val});

forward_event(redraw, _, _) ->
    keep;
forward_event(_Ev, _Win, _State) ->
    %% ?dbg("Ignored: ~p~n",[_Ev]),
    keep.

%% A new matcap image is active: rotation and look adjustments go back to the defaults.
matcap_changed(Image, Window, State0) ->
    SliderRef = wxWindow:findWindowById(?MATCAP_ROTATE),
    Slider = wx:typeCast(SliderRef, wxSlider),
    wings_pref:set_value(matcap_texture, Image),
    wings_pref:set_value(matcap_rotate, 0.0),
    wxSlider:setValue(Slider, 0),
    State1 = reset_matcap_adjusts(State0, matcap_image_keys()),
    wings_wm:dirty(),
    change_state(Window, State1#{matcap_texture := Image, matcap_rotate := 0.0}).

%% save_matcap(Window, State) -> keep | fun()
%% Asks for a file name and saves the matcap image with the colour sliders applied.
save_matcap(Window, #{matcap_texture:=Image}=State) ->
    Ext = string:lowercase(filename:extension(Image)),
    ExtDesc = proplists:get_value(Ext, wings_image:image_formats(), ?__(1, "Image File")),
    Props = [{title,?__(2, "Save MatCap")},
             {directory,matcap_save_dir()},
             {default_filename,filename:basename(Image)},
             {ext,Ext},{ext_desc,ExtDesc}],
    Save = fun(FileName) -> save_matcap_image(FileName, Window, State) end,
    wings_plugin:call_ui({file,save_dialog,Props,Save}).

matcap_save_dir() ->
    Lib = wings_pref:get_value(matcap_lib, ""),
    case filelib:is_dir(Lib) of
        true -> Lib;
        false -> home_dir()
    end.

home_dir() ->
    case init:get_argument(home) of
        {ok, [[Dir|_]|_]} -> Dir;
        error -> wings_pref:get_value(current_directory)
    end.

save_matcap_image(FileName, Window, #{matcap_texture:=Image}=State) ->
    #{matcap_hue:=Hue, matcap_saturation:=Sat,
      matcap_brightness:=Bri, matcap_contrast:=Con} = State,
    case wings_image:image_read([{filename,Image}]) of
        #e3d_image{}=Img ->
            Adjusted = wings_light:adjust_matcap_image(Img, {Hue,Sat,Bri,Con}),
            case wpa:image_write([{image,Adjusted},{filename,FileName}]) of
                ok ->
                    matcap_saved(FileName, Window, State);
                Error ->
                    Msg = io_lib:format(?__(1, "Could not save image file: ~s\n Reason: ~p"),
                                        [FileName, Error]),
                    wings_u:message(Msg),
                    keep
            end;
        ReadError ->
            handle_error(file, ReadError, Image),
            keep
    end.

%% The saved image becomes the matcap, so the colour sliders go back to zero.
matcap_saved(FileName, Window, State0) ->
    wings_pref:set_value(matcap_lib, filename:dirname(FileName)),
    case wings_light:load_matcap_texture(FileName) of
        {file_error, Err} ->
            handle_error(file, Err, FileName),
            keep;
        ok ->
            wings_pref:set_value(matcap_texture, FileName),
            %% The picker is not updated: its dialog opens in the folder of
            %% the path it shows, which should stay the matcap library.
            State1 = reset_matcap_adjusts(State0, matcap_color_keys()),
            wings_wm:dirty(),
            change_state(Window, State1#{matcap_texture := FileName})
    end.

image_wildcard() ->
    ?__(1, "Image files")++" (*.png;*.jpg;*.jpeg)|*.png;*.jpg;*.jpeg|"++
        ?__(2, "All files")++" (*.*)|*.*".

handle_error(opencl, {error, Reason}, _Image) ->
    wings_u:message(io_lib:format(?__(1, "Can not use OpenCL, environment map will not be loaded\n Reason: ~p"),
                                  [Reason]));
handle_error(file, {error, Reason}, Image) ->
    wings_u:message(io_lib:format(?__(2, "Could not load image file: ~s\n Reason: ~p"),
                                  [Image, Reason])).

%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%% Window process

init([Frame, _Ps, Os]) ->
    Panel = wxPanel:new(Frame),
    wxPanel:setFont(Panel, ?GET(system_font_wx)),
    #{bg:=BG} = _Cs = wings_frame:get_colors(),
    Szr = wxBoxSizer:new(?wxVERTICAL),
    wxPanel:setBackgroundColour(Panel, BG),

    BSz = 20,
    SubFlags = [{border, BSz}, {flag, ?wxEXPAND bor ?wxLEFT}],

    LightSz = wxStaticBoxSizer:new(?wxVERTICAL, Panel, [{label, ?__(1, "Light Settings")}]),
    CamL = create_cameralight(Panel, LightSz, SubFlags),
    MatCapL = create_matcap(Panel, LightSz, SubFlags),
    SceneL = create_scenelight(Panel, LightSz, SubFlags),
    wxSizer:add(Szr, LightSz, [{border, 5}, {flag, ?wxEXPAND bor ?wxALL}]),

    CameraSz = wxStaticBoxSizer:new(?wxVERTICAL, Panel, [{label, ?__(2, "Camera Settings")}]),
    CamS = create_camera(Panel, CameraSz, SubFlags),
    wxSizer:add(Szr, CameraSz, [{border, 5}, {flag, ?wxEXPAND bor ?wxALL}]),

    wxPanel:setSizer(Panel, Szr),
    State0 = #{camera_light => CamL, scene_lights => SceneL,
               matcap_light => MatCapL, camera_opts => CamS},
    State = ids_to_path(State0),
    wxWindow:connect(Panel, command_radiobutton_selected),
    wxWindow:connect(Panel, command_slider_updated),
    case os:type() of
        {_, linux} ->
            ignore;
        _ ->
            Children = [wxStaticBoxSizer:getStaticBox(LightSz), wxStaticBoxSizer:getStaticBox(CameraSz)
                       | wxWindow:getChildren(Panel)],
            [wxWindow:connect(Win, enter_window, [{userData, {win, Panel}}]) || Win <- Children]
    end,
    [setup_gui(Key,Val,State) || {Key,Val} <- Os],
    {Panel, State}.

create_cameralight(Panel, LightSz, SubFlags) ->
    CamLiLB = wxRadioButton:new(Panel, ?CAM_LIGHT, ?__(2, "Camera Light"), [{style, ?wxRB_GROUP}]),
    Desc = ?__(3, "Camera light, emulates a physically based renderer, uses all material properties"),
    wxWindow:setToolTip(CamLiLB, wxToolTip:new(Desc)),
    CamLiSz = wxBoxSizer:new(?wxVERTICAL),

    PosCtrlX = wxSlider:new(Panel, ?CAM_POSX, 0, -50, 50, [{style, ?wxSL_HORIZONTAL}]),
    wxWindow:setToolTip(PosCtrlX, wxToolTip:new(?__(41, "Camera light horizontal position offset."))),
    PosSzX = pre_text(?__(4, "Horizontal:"), PosCtrlX, Panel),

    PosCtrlY = wxSlider:new(Panel, ?CAM_POSY, 0, -50, 50, [{style, ?wxSL_HORIZONTAL}]),
    wxWindow:setToolTip(PosCtrlY, wxToolTip:new(?__(51, "Camera light vertical position offset."))),
    PosSzY = pre_text(?__(5, "Vertical:"), PosCtrlY, Panel),

    ColCtrl = ww_color_ctrl:new(Panel, ?CAM_COL, [{col, {1.0,1.0,1.0}}]),
    ColSz = pre_text(?__(6, "Color:"), ColCtrl, Panel),

    wxSizer:add(CamLiSz, PosSzX, [{flag, ?wxEXPAND}]),
    wxSizer:add(CamLiSz, PosSzY, [{flag, ?wxEXPAND}]),
    wxSizer:add(CamLiSz, ColSz),

    wxSizer:add(LightSz, CamLiLB),
    wxSizer:add(LightSz, CamLiSz, SubFlags),
    wxSizer:addSpacer(LightSz, ?SPACER_SIZE),
    ok = ww_color_ctrl:connect(ColCtrl, col_changed),
    #{radio => CamLiLB, sz => CamLiSz,
      x_slider => PosCtrlX, y_slider => PosCtrlY, col => ColCtrl,
      ids => [{radio, ?CAM_LIGHT}, {pos_x, ?CAM_POSX}, {pos_y, ?CAM_POSY}, {col, ?CAM_COL}]}.

create_matcap(Panel, LightSz, SubFlags) ->
    MatCapLB = wxRadioButton:new(Panel, ?MATCAP_LIGHT, ?__(1, "MatCap"), []),
    Desc = ?__(2, "Baked lighting texture, ignores scene lights and "
                  "projects a pre-rendered sphere onto the model."),
    wxWindow:setToolTip(MatCapLB, wxToolTip:new(Desc)),
    MatCapSz   = wxBoxSizer:new(?wxVERTICAL),

    MatPath = filename:join([wings_util:lib_dir(wings), "textures", "matcap"]),
    ImageCtrl = wxFilePickerCtrl:new(Panel, ?MATCAP_TEXTURE, [{path, MatPath},
                                                              {message, ?__(7, "Select MatCap Image")},
                                                              {wildcard, image_wildcard()}]),
    ImageSz = pre_text(?__(3, "Image:"), ImageCtrl, Panel),
    wxSizer:add(MatCapSz, ImageSz, [{flag, ?wxEXPAND}]),

    MatcapRotate = wxSlider:new(Panel, ?MATCAP_ROTATE, 0, -180, 180, [{style, ?wxSL_HORIZONTAL}]),
    wxWindow:setToolTip(MatcapRotate, wxToolTip:new(?__(5, "Set MatCap texture Rotation"))),
    RotateSz = pre_text(?__(6, "Rotation:"), MatcapRotate, Panel),
    wxSizer:add(MatCapSz, RotateSz, [{flag, ?wxEXPAND}]),

    AddSlider =
        fun({Key,Min,Max,Def,Label,Tip}, {Id,Ctrls,Ids}) ->
            Slider = wxSlider:new(Panel, Id, Def, Min, Max, [{style, ?wxSL_HORIZONTAL}]),
            wxWindow:setToolTip(Slider, wxToolTip:new(Tip)),
            SliderSz = pre_text(Label, Slider, Panel),
            wxSizer:add(MatCapSz, SliderSz, [{flag, ?wxEXPAND}]),
            {Id+1, Ctrls#{Key => Slider}, [{{adjust,Key}, Id}|Ids]}
        end,
    {_, AdjustCtrls, AdjustIds} = lists:foldl(AddSlider, {?MATCAP_ADJUST, #{}, []}, matcap_adjusts()),

    DefaultBtn = wxButton:new(Panel, ?MATCAP_DEFAULT, [{label, ?__(15, "Default")}]),
    wxWindow:setToolTip(DefaultBtn, wxToolTip:new(?__(16, "Use the default MatCap image set in the Preferences"))),
    SaveBtn = wxButton:new(Panel, ?MATCAP_SAVE, [{label, ?__(13, "Save MatCap...")}]),
    wxWindow:setToolTip(SaveBtn, wxToolTip:new(?__(14, "Save the MatCap image with the hue, saturation, "
                                                       "brightness and contrast applied"))),
    ResetBtn = wxButton:new(Panel, ?MATCAP_RESET, [{label, ?__(11, "Reset colors")}]),
    wxWindow:setToolTip(ResetBtn, wxToolTip:new(?__(12, "Reset hue, saturation, brightness and contrast"))),
    BtnSz = wxBoxSizer:new(?wxHORIZONTAL),
    wxSizer:add(BtnSz, DefaultBtn),
    wxSizer:addSpacer(BtnSz, ?SPACER_SIZE),
    wxSizer:add(BtnSz, SaveBtn),
    wxSizer:addSpacer(BtnSz, ?SPACER_SIZE),
    wxSizer:add(BtnSz, ResetBtn),
    wxSizer:add(MatCapSz, BtnSz, [{flag, ?wxALIGN_RIGHT}]),

    UseDiffuse = wxCheckBox:new(Panel, ?MATCAP_USE_MATERIAL, ?__(4, "Blend material"), [{style,?wxALIGN_LEFT}]),
    wxSizer:add(MatCapSz, UseDiffuse, [{flag, ?wxEXPAND}]),

    wxSizer:add(LightSz, MatCapLB),
    wxSizer:add(LightSz, MatCapSz, SubFlags),
    wxSizer:addSpacer(LightSz, ?SPACER_SIZE),
    wxCheckBox:connect(UseDiffuse, command_checkbox_clicked),
    wxButton:connect(DefaultBtn, command_button_clicked),
    wxButton:connect(SaveBtn, command_button_clicked),
    wxButton:connect(ResetBtn, command_button_clicked),
    wxFilePickerCtrl:connect(ImageCtrl, command_filepicker_changed),
    #{radio => MatCapLB, sz => MatCapSz, matcap_texture => ImageCtrl,
        matcap_use_material => UseDiffuse, matcap_rot_slider => MatcapRotate,
        adjust => AdjustCtrls,
        ids => [{radio, ?MATCAP_LIGHT}, {matcap_texture, ?MATCAP_TEXTURE},
            {matcap_use_material, ?MATCAP_USE_MATERIAL}, {matcap_rot_slider, ?MATCAP_ROTATE},
            {matcap_reset, ?MATCAP_RESET}, {matcap_save, ?MATCAP_SAVE},
            {matcap_default, ?MATCAP_DEFAULT} | AdjustIds]}.

%% matcap_adjusts() -> [{Key, Min, Max, Default, Label, ToolTip}]
%% The sliders that change the matcap texture look, in the order they are shown.
matcap_adjusts() ->
    [{matcap_scale, 80, 100, ?MATCAP_DEF_SCALE, ?__(1, "Scale:"),
      ?__(2, "Set the part of the MatCap texture that is used, a smaller value hides a dark border")},
     {matcap_hue, -180, 180, 0, ?__(3, "Hue:"),
      ?__(4, "Shift the MatCap texture hue, in degrees")},
     {matcap_saturation, -100, 100, 0, ?__(5, "Saturation:"),
      ?__(6, "Set the MatCap texture saturation")},
     {matcap_brightness, -50, 50, 0, ?__(7, "Brightness:"),
      ?__(8, "Set the MatCap texture brightness")},
     {matcap_contrast, -50, 50, 0, ?__(9, "Contrast:"),
      ?__(10, "Set the MatCap texture contrast")},
     {matcap_roughness, 0, 100, 0, ?__(11, "Roughness blur:"),
      ?__(12, "Blur the MatCap texture by the material roughness, needs Blend material")}].

matcap_color_keys() ->
    [matcap_hue, matcap_saturation, matcap_brightness, matcap_contrast].

%% The sliders that belong to the matcap image, not to the material blend
matcap_image_keys() ->
    [matcap_scale|matcap_color_keys()].

%% reset_matcap_adjusts(State, Keys) -> State
%% Puts the sliders in Keys back to the default value.
reset_matcap_adjusts(State0, Keys) ->
    Reset =
        fun({Key,_,_,Def,_,_}, {Id,State}) ->
            Selected = lists:member(Key, Keys),
            case Selected of
                true ->
                    SliderRef = wxWindow:findWindowById(Id),
                    Slider = wx:typeCast(SliderRef, wxSlider),
                    wxSlider:setValue(Slider, Def),
                    wings_pref:set_value(Key, Def),
                    {Id+1, State#{Key := Def}};
                false ->
                    {Id+1, State}
            end
        end,
    {_, State1} = lists:foldl(Reset, {?MATCAP_ADJUST, State0}, matcap_adjusts()),
    State1.

create_scenelight(Panel, LightSz, SubFlags) ->
    SceneLB = wxRadioButton:new(Panel, ?SCENE_LIGHT, ?__(10, "Scene Light"), []),
    Desc = ?__(3, "Scene light, uses the scene lights, emulates a physically "
                  "based renderer, uses all material properties"),
    wxWindow:setToolTip(SceneLB, wxToolTip:new(Desc)),

    SceneSz = wxBoxSizer:new(?wxVERTICAL),
    wxSizer:add(LightSz, SceneLB),
    wxSizer:add(LightSz, SceneSz, SubFlags),
    wxSizer:addSpacer(LightSz, ?SPACER_SIZE),
    #{radio => SceneLB, sz => SceneSz,
      ids => [{radio, ?SCENE_LIGHT}]}.

create_camera(Panel, TopSz, SubFlags) ->
    ExpCtrl = wxSlider:new(Panel, ?CAM_EXP_SLIDER, 0, -9, 9, [{style, ?wxSL_HORIZONTAL}]),
    ExpSz = pre_text(?__(0, "Exposure:"), ExpCtrl, Panel),
    SeeBg = wxCheckBox:new(Panel, ?CAM_BG, ?__(1, "View environment"), [{style,?wxALIGN_LEFT}]),
    CamSz = wxBoxSizer:new(?wxVERTICAL),
    SeeBgBlur = wxSlider:new(Panel, ?CAM_BG_SLIDER, 30, 0, 100, [{style, ?wxSL_HORIZONTAL}]),
    wxWindow:setToolTip(SeeBgBlur, wxToolTip:new(?__(21, "Set Environment blur"))),
    BlurSz = pre_text(?__(2, "Env Blur:"), SeeBgBlur, Panel),
    SeeBgRotate = wxSlider:new(Panel, ?CAM_BG_ROTATE, 0, -100, 100, [{style, ?wxSL_HORIZONTAL}]),
    wxWindow:setToolTip(SeeBgRotate, wxToolTip:new(?__(22, "Set Environment Rotation"))),
    RotateSz = pre_text(?__(4, "Env Rotation:"), SeeBgRotate, Panel),

    ImageCtrl = wxFilePickerCtrl:new(Panel, ?CAM_BG_IMAGE, [{message, ?__(7, "Select Environment Image")}, 
                                                            {wildcard, image_wildcard()}]),
    ImageSz = pre_text(?__(3, "Env Image:"), ImageCtrl, Panel),

    wxSizer:add(CamSz, ExpSz, [{flag, ?wxEXPAND}]),
    wxSizer:addSpacer(CamSz, ?SPACER_SIZE),
    wxSizer:add(CamSz, SeeBg),
    wxSizer:add(CamSz, BlurSz, [{flag, ?wxEXPAND}]),
    wxSizer:add(CamSz, RotateSz, [{flag, ?wxEXPAND}]),
    wxSizer:add(CamSz, ImageSz, [{flag, ?wxEXPAND}]),
    wxSizer:add(TopSz, CamSz, SubFlags),
    wxSizer:addSpacer(TopSz, ?SPACER_SIZE),
    wxCheckBox:connect(SeeBg, command_checkbox_clicked),
    wxFilePickerCtrl:connect(ImageCtrl, command_filepicker_changed),
    #{bg => SeeBg, bg_slider => SeeBgBlur, bg_rot_slider => SeeBgRotate,
      exp_slider => ExpCtrl, bg_image => ImageCtrl,
      ids => [{exp_slider, ?CAM_EXP_SLIDER},
              {bg, ?CAM_BG}, {bg_slider, ?CAM_BG_SLIDER}, {bg_rot_slider, ?CAM_BG_ROTATE},
              {bg_image, ?CAM_BG_IMAGE}]}.

pre_text(String, Ctrl, Parent) ->
    Sz = wxBoxSizer:new(?wxHORIZONTAL),
    Txt = wxStaticText:new(Parent, ?wxID_ANY, String),
    wxSizer:add(Sz, Txt, [{flag, ?wxALIGN_CENTER_VERTICAL}]),
    wxSizer:setItemMinSize(Sz, Txt, ?AlignSz, -1),
    wxSizer:add(Sz, Ctrl, [{proportion,1}]),
    Sz.

setup_gui(light, camera_light, #{camera_light:=Cam}) ->
    #{radio:=Button} = Cam,
    wxRadioButton:setValue(Button, true);
setup_gui(light, scene_lights, #{scene_lights:=Cam}) ->
    #{radio:=Button} = Cam,
    wxRadioButton:setValue(Button, true);
setup_gui(light, matcap_light, #{matcap_light:=Cam}) ->
    #{radio:=Button} = Cam,
    wxRadioButton:setValue(Button, true);

setup_gui(have_scene_light, Bool, #{scene_lights:=Cam}) ->
    %% Scene light is available
    #{radio:=Button} = Cam,
    wxRadioButton:enable(Button, [{enable, Bool}]);

setup_gui(cam_exposure, Val, #{camera_opts:=Cam}) ->
    #{exp_slider:=Slider} = Cam,
    wxSlider:setValue(Slider, round(math:log(Val)) * 3);
setup_gui(cam_bg, Bool, #{camera_opts:=Cam}) ->
    #{bg:=OnOff, bg_slider:=Slider} = Cam,
    wxCheckBox:setValue(OnOff, Bool),
    wxSlider:enable(Slider, [{enable, Bool}]);
setup_gui(cam_bg_blur, Val, #{camera_opts:=Cam}) ->
    #{bg_slider:=Slider} = Cam,
    wxSlider:setValue(Slider, round(Val*100));
setup_gui(cam_bg_rotate, Val, #{camera_opts:=Cam}) ->
    #{bg_rot_slider:=Slider} = Cam,
    wxSlider:setValue(Slider, round(Val*100));
setup_gui(cam_bg_image, FileName, #{camera_opts:=Cam}) ->
    #{bg_image:=Slider} = Cam,
    wxFilePickerCtrl:setPath(Slider, FileName);

setup_gui(cam_pos_x, Val, #{camera_light:=Cam}) ->
    #{x_slider:=Slider} = Cam,
    wxSlider:setValue(Slider, round(Val*2));
setup_gui(cam_pos_y, Val, #{camera_light:=Cam}) ->
    #{y_slider:=Slider} = Cam,
    wxSlider:setValue(Slider, round(Val*2));
setup_gui(cam_col, RGB, #{camera_light:=Cam}) ->
    #{col:=Ctrl} = Cam,
    ww_color_ctrl:setColor(Ctrl, RGB);

setup_gui(matcap_texture, FileName, #{matcap_light:=Cam}) ->
    #{matcap_texture:=Slider} = Cam,
    wxFilePickerCtrl:setPath(Slider, FileName);
setup_gui(matcap_rotate, Val, #{matcap_light:=Cam}) ->
    #{matcap_rot_slider:=Slider} = Cam,
    wxSlider:setValue(Slider, round(Val));
setup_gui(Key, Val, #{matcap_light:=#{adjust:=Adjust}}) when is_map_key(Key, Adjust) ->
    #{Key:=Slider} = Adjust,
    wxSlider:setValue(Slider, Val);
setup_gui(matcap_use_material, Bool, #{matcap_light:=Cam}) ->
    #{matcap_use_material:=Ctrl, adjust:=#{matcap_roughness:=Slider}} = Cam,
    wxCheckBox:setValue(Ctrl, Bool),
    wxSlider:enable(Slider, [{enable, Bool}]);
setup_gui(_Key, _Val, _) ->
    ?dbg("Missing impl: ~p ~p~n",[_Key,_Val]),
    ok.


%%%%%%%%%%%%%

handle_event(#wx{id=?CAM_BG,event=#wxCommand{type=command_checkbox_clicked, commandInt = Val}=Ev},
             #{ids:=Ids, camera_opts:=Cam} = State) ->
    What = maps:get(?CAM_BG, Ids),
    forward_setting(What, Ev),
    #{bg_slider:=Slider} = Cam,
    wxSlider:enable(Slider, [{enable, Val == 1}]),
    {noreply, State};
handle_event(#wx{id=?MATCAP_USE_MATERIAL,event=#wxCommand{type=command_checkbox_clicked, commandInt = Val}=Ev},
             #{ids:=Ids, matcap_light:=#{adjust:=#{matcap_roughness:=Slider}}} = State) ->
    What = maps:get(?MATCAP_USE_MATERIAL, Ids),
    forward_setting(What, Ev),
    wxSlider:enable(Slider, [{enable, Val == 1}]),
    {noreply, State};
handle_event(#wx{id=Id, event=#wxMouse{type=enter_window}}=Ev, #{ids:=Ids} = State) ->
    Msg = case maps:get(Id, Ids, none) of
              {camera_light, col} -> ?__(2, "Change light color");
              {camera_light, _} -> ?__(3, "Change light position");
              {camera_opts, exp_slider} -> ?__(10, "Change exposure");
              {camera_opts, bg} -> ?__(11, "Show environment");
              {camera_opts, bg_slider} -> ?__(12, "Blur environment");
              {camera_opts, bg_rot_slider} -> ?__(14, "Rotate environment");
              {camera_opts, bg_image} -> ?__(13, "Change environment image");
              {matcap_light, matcap_texture} -> ?__(15, "Change matcap texture");
              {matcap_light, matcap_rot_slider} -> ?__(16, "Rotate matcap texture");
              {matcap_light, {adjust,_}} -> ?__(18, "Adjust matcap texture look");
              {matcap_light, matcap_reset} -> ?__(19, "Reset matcap color adjustments");
              {matcap_light, matcap_default} -> ?__(21, "Use the default matcap image");
              {matcap_light, matcap_save} -> ?__(20, "Save matcap image with the color adjustments");
              {matcap_light, matcap_use_material} -> ?__(17, "Blend material colors and maps with the matcap texture");
              _What -> ?__(1, "Edit camera and light settings")
          end,
    wings_status:message(?MODULE, Msg),
    wings_frame ! Ev,
    {noreply, State};
handle_event(#wx{id=Id,event=Ev}, #{ids:=Ids} = State) ->
    What = maps:get(Id, Ids),
    forward_setting(What, Ev),
    {noreply, State};
handle_event(Ev, State) ->
    ?dbg("Unhandled ev: ~p~n",[Ev]),
    {noreply, State}.

handle_call(_Req, _From, State) ->
    ?dbg("~p:~p Got unexpected call ~p~n", [?MODULE,?LINE, _Req]),
    {reply, error, State}.

handle_cast({update, {Key, Val}}, State) ->
    setup_gui(Key, Val, State),
    {noreply, State};
handle_cast(_Req, State) ->
    ?dbg("~p:~p Got unexpected cast ~p~n", [?MODULE,?LINE, _Req]),
    {noreply, State}.

handle_info({col_changed, Id, _RGB} = Ev, #{ids:=Ids} = State) ->
    What = maps:get(Id, Ids),
    forward_setting(What, Ev),
    {noreply, State};
handle_info(parent_changed, State) ->
    %% Ignore
    {noreply, State};
handle_info(_Msg, State) ->
    ?dbg("~p:~p Got unexpected info ~p~n", [?MODULE,?LINE, _Msg]),
    {noreply, State}.

terminate(_Reason, _State) ->
    wings ! {wm, {delete, ?MODULE}},
    normal.

%%%%%%%%%%%%%

forward_setting(What, #wxCommand{type=command_checkbox_clicked, commandInt = Val}) ->
    wings_wm:psend(?MODULE, {apply, What, Val == 1});
forward_setting(What, #wxCommand{type=command_slider_updated, commandInt = Val}) ->
    wings_wm:psend(?MODULE, {apply, What, Val});
forward_setting(What, #wxFileDirPicker{type=command_filepicker_changed, path = Path}) ->
    wings_wm:psend(?MODULE, {apply, What, Path});
forward_setting(What, {col_changed, _, RGB}) ->
    wings_wm:psend(?MODULE, {apply, What, RGB});
forward_setting(What, _Ev) ->
    wings_wm:psend(?MODULE, {apply, What, []}),
    ok.

ids_to_path(State) ->
    IdsToPath = [{Id, {Key1, Key2}} ||
                    {Key1, #{ids:=Ids}} <- maps:to_list(State),
                    {Key2, Id} <- Ids
                ],
    State#{ids => maps:from_list(IdsToPath)}.
