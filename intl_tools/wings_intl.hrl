%%
%%  wings_intl.hrl --
%%
%%     Defines for translations
%%
%%  Copyright (c) 2001-2011 Bjorn Gustavsson
%%
%%  See the file "license.terms" for information on usage and redistribution
%%  of this file, and for a DISCLAIMER OF ALL WARRANTIES.
%%
%%     $Id$
%%

%% LANG_PT is always defined by erl.mk which should be included in all Makefiles,
%%   but hopefully not by tools like 'elp'.
-ifdef(LANG_PT).
-compile({parse_transform,tools}).
-endif.

-define(STR(A,B,Str), wings_lang:str({?MODULE,A,B},Str)).
-define(__(Key,Str), wings_lang:str({?MODULE,?FUNCTION_NAME,Key},Str)).
