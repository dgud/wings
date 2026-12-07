ifeq ($(WSLcross), true)
    ERL=erl.exe
    ERLC=erlc.exe
    ESCRIPT=escript.exe
else
    ERL=erl
    ERLC=erlc
    ESCRIPT=escript
endif

ERL_COMPILE_FLAGS += -DLANG_PT
