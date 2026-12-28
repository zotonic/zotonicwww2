{% extends "base_noscript.tpl" %}

{# The editor supplies its own fixed navigation and admin styles. #}
{% block _html_head %}
    {% all include "_html_head.tpl" %}
    {% lib "css/jquery.loadmask.css" "css/z.growl.css" "css/z.image-placeholder.css" %}
    {% block html_head_extra %}{% endblock %}
    <style nonce="{{ m.req.csp_nonce }}">
        body { padding-top: 5rem; }
        nav.navbar-fixed-top { background: var(--bs-body-bg); }
    </style>
{% endblock %}

{% block _js_include %}
    {% block navbar %}{% endblock %}
    {% include "_js_include.tpl" %}
    {% block _js_include_extra %}{% endblock %}
    {% script %}
{% endblock %}
