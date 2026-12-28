%% @doc Shared page navigation for sidebar menus.
%% @end

%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%%
%%     http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.

-module(m_zotonicwww2_sidebar).
-moduledoc("Find the visible sidebar menus containing a page, in menu order.
Menu membership is maintained by mod_menu. Check the visible tree as well,
as the page can be nested below an unpublished section.").
-behaviour(zotonic_model).

-export([m_get/3, menus/2]).

-include_lib("zotonic_core/include/zotonic.hrl").

-spec m_get(list(), term(), z:context()) -> {ok, {term(), list()}} | {error, term()}.
m_get([<<"navigation">>, Resource | Rest], _Msg, Context) ->
    Menus = menus(m_rsc:rid(Resource, Context), Context),
    Pages = [Id || #{items := Items} <- Menus, {Id, _, _} <- Items, is_integer(Id)],
    {ok, {#{menus => Menus, pages => Pages}, Rest}};
m_get(_, _, _) ->
    {error, unknown_path}.

-spec menus(m_rsc:resource_id() | undefined, z:context()) -> [map()].
menus(undefined, _Context) ->
    [];
menus(Id, Context) ->
    [
        #{id => Menu, items => mod_menu:menu_flat(Tree, Context),
          trail => filter_menu_trail:menu_trail(Id, Tree, Context),
          children => [m_rsc:rid(Child, Context) || #rsc_tree{id = Child} <- Children]}
        || Menu <- m_edge:subjects(Id, hasmenupart, Context),
           m_rsc:is_a(Menu, sidebar_menu, Context),
           m_rsc:is_visible(Menu, Context),
           Tree <- [mod_menu:get_menu(Menu, Context)],
           Children <- [mod_menu:menu_subtree(Tree, Id, Context)],
           is_list(Children)
    ].
