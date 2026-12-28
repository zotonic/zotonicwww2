%% Run on a development site. Use committed menu edits so that mod_menu's
%% update notifications and cache invalidation run as they do in Admin.
-module(zotonicwww2_sidebar_integration).
-export([run/1]).

run(Context) ->
    development = m_site:environment(Context),
    true = z_acl:is_admin(Context),
    fixtures([adminguide, cookbook, module, hidden, menu, sidebar_menu, sidebar_menu], [], Context).

fixtures([Category | Rest], Ids, Context) ->
    Type = case Category of hidden -> text; _ -> Category end,
    {ok, Id} = m_rsc:insert(#{
        <<"title">> => <<"Sidebar integration test">>,
        <<"category_id">> => Type,
        <<"is_published">> => Category =/= hidden
    }, Context),
    try fixtures(Rest, [Id | Ids], Context)
    after ok = m_rsc:delete(Id, Context) end;
fixtures([], [Other, Menu, Normal, Hidden, Module, Recipe, Guide], Context) ->
    Public = z_acl:anondo(Context),
    Read = fun(Id) -> m_zotonicwww2_sidebar:menus(Id, Public) end,
    {ok, Normal} = mod_menu:set_menu(Normal, [Guide], Context),
    [] = Read(Guide),
    {ok, Menu} = mod_menu:set_menu(Menu, [{Guide, [Recipe, Hidden, Module]}], Context),
    [#{id := Menu, children := [Recipe, Module]}] = Read(Guide),
    [#{trail := [Guide, Recipe], children := []} = Sidebar] = Read(Recipe),
    {Html, _} = z_template:render_to_iolist("_sidebar_menu.tpl",
        #{id => Recipe, sidebar => Sidebar}, Public),
    Nav = iolist_to_binary(Html),
    [_] = binary:matches(Nav, <<"aria-current=\"page\"">>),
    [_, _, _] = binary:matches(Nav, <<"<a href=">>),
    [_, _] = binary:matches(Nav, <<"<ul>">>),
    [] = Read(Hidden),
    {ok, Other} = mod_menu:set_menu(Other, [Recipe], Context),
    [_, _] = Read(Recipe),
    {ok, Other} = m_rsc:update(Other, #{<<"is_published">> => false}, Context),
    [#{id := Menu}] = Read(Recipe),
    {ok, Menu} = mod_menu:set_menu(Menu, [{Guide, [Module, Recipe]}], Context),
    [#{children := [Module, Recipe]}] = Read(Guide),
    {ok, Menu} = mod_menu:set_menu(Menu, [{Hidden, [Recipe]}], Context),
    [] = Read(Guide),
    [] = Read(Recipe),
    true = lists:member(Menu, m_edge:subjects(Recipe, hasmenupart, Context)),
    ok.
