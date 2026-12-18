<!DOCTYPE html>

<!--
  This is the page template that is the basis for all other page templates.
  The base template MUST be called 'base.tpl'.
  It defines the basic layout, and includes the common css and javascript.
-->

<!--
  The current language is available in the variable 'z_language'.
  The block 'html_attr' allows to add extra attributes to the html tag and is used
  by the logon templates to pass the continuation URL.
-->
<html xml:lang="{{ z_language }}" lang="{{ z_language }}" class="environment-{{ m.site.environment }}" {% block html_attr %}{% endblock %}>

  <head>
    <meta charset="utf-8">
    <meta http-equiv="X-UA-Compatible" content="IE=edge">
    <meta name="viewport" content="width=device-width, initial-scale=1">

    <!-- A block is defined to allow other templates to set their own title -->
    <!-- If not on the home page, include the page's title -->
    <title>
      {% block title %}
        {% if id and id.name != 'page_home' %}{{ id.title }} @ {% endif %} {{ m.site.title }}
      {% endblock %}
    </title>

    <!--
      There is a default favicon dispatch in the mod_base. The favicon.ico
      file is located in apps/zotonic_mod_base/priv/lib/images/favicon.ico
      Place your own favicon.ico file in your site's priv/lib/images/
      directory to overrule this favicon.ico file. Or add your own dispatch.
    -->
    <link rel="shortcut icon" type="image/x-icon" href="{% url favicon %}">
    <link rel="apple-touch-icon" sizes="180x180" href="/apple-touch-icon.png">
    <link rel="icon" type="image/png" sizes="32x32" href="/lib/images/favicon/favicon-32x32.png">
    <link rel="icon" type="image/png" sizes="16x16" href="/lib/images/favicon-16x16.png">
    <link rel="manifest" href="/site.webmanifest">

    <!--
      The lib tag combines css or js files into a single link or script element
      All lib files can be found in the "priv/lib/" folders of active modules
      or sites.
    -->
    {% lib
          "css/bootstrap.css"
          "css/z.modal.css"
          "css/logon.css"
          "css/survey.css"
          "css/z.image-placeholder.css"
          minify
    %}

    {% lib
          "font-awesome-4/css/font-awesome.css"
          async
          minify
    %}

    <!--
      The following "all include" fetches templates from modules into the <head/>
      Examples are Google Analytics, Atom feeds, and SEO meta tags.
      Convention is to start included templates with a '_', this to make
      them different from page templates that start with a letter.
    -->
    {% all include "_html_head.tpl" %}

    <!--
      Convention is to add a block 'html_head_extra' so that standard pages
      like the logon page can inject some extra elements into the <head/> section.
    -->
    {% block html_head_extra %}{% endblock %}
  </head>

  <!--
    It is a convention to add the current page's name and its categories as
    classes to the body tag. This allows easier styling of category specific pages.
    The 'body_class' and 'body_attrs' block allows to add your extra classes
    or attributes to the body tag.
    The 'data-cotonic-pathname-search' is used by the Cotonic UI components

    'id.name' is the unique name of the resource being displayed, it can be undefined.
    'is_a' is a list of the category and parent categories this page belongs to, the most
    specific category is mentioned last.
  -->
  <body class="{% block body_class %}page-{{ id.name }}{% endblock %} {% for cat in id.is_a %}cat-{{ cat }} {% endfor %}"
        {% block body_attrs %}{% endblock %}
        data-cotonic-pathname-search="{% cotonic_pathname_search %}">

    <a class="skip-link" href="#content">{_ Skip to content _}</a>

    <!-- Top of page header -->
    <div id="header-wrapper">
      <header id="header">
        {% include "_nav_header.tpl" %}
      </header>
    </div>

    {% include "_search_overlay.tpl" %}

    <!-- Optional page header -->
    {% block page_header %}{% endblock %}

    <!-- Main content including footer -->
    <div id="content-wrapper">

      <!--
        Convention is to give the element that contains the page content
        the id 'content'
      -->
      <main id="content" tabindex="-1">
        {% include "_page_status_banner.tpl" id=id %}
        <!--
          There MUST be a 'content_area' block where pages like
          the logon.tpl can place their content. This should maximize
          the available space.
        -->
        {% block content_area %}
          <!-- This block is only for this site -->
          {% block content_before %}
          {% endblock %}
          <!--
            There MUST be a 'content' block for pages to place
            content that doesn't need to have maximum available space
          -->
          {% block content %}
          {% endblock %}
          <!--
            The block 'below_body' is used by some modules to add
            content, it MUST be present to allow those modules to
            work properly.
            Example is 'mod_survey' which adds buttons for survey pages.
          -->
          {% block below_body %}
          {% endblock %}

          {# Category resources share this navigation, including named category
           # pages which provide their own content_after block. #}
          {% block category_navigation %}
            {% if id.is_a.category %}
              {% include "_category_tree_navigation.tpl" id=id %}
            {% endif %}
          {% endblock %}

          <!-- This block is only for this site -->
          {% block content_after %}
          {% endblock %}

          {# Related resources are selected for all resources in the text
           # category tree. The partial performs the category check. #}
          {% include "_page_related.tpl" %}
        {% endblock %}
      </main>

      <!-- Convention is to wrap the page footer in a block 'footer' -->
      {% block footer %}
        {% include "_nav_footer.tpl" %}
      {% endblock %}

    </div>

    {% include "_floating_edit_button.tpl" %}

    <!--
      Like the '_html_head.tpl' above, this allows modules to add
      code and/or markup to the end of the body element.
      It MUST be present for modules like mod_auth2fa
    -->
    {% all include "_html_body.tpl" %}

    <!--
      Include a template that includes all JavaScript files.
      Convention is to call this template '_js_include.tpl'
    -->
    {% include "_js_include.tpl" %}

    {% block extra_js %}{% endblock %}

    <!--
      The 'script' tag places all the JavaScript collected from the
      the 'javascript' and other tags in the templates. It also inlines
      the code to start the server/client websocket bridge.
    -->
    {% script %}

  </body>

</html>
