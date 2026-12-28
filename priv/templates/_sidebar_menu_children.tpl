{% with m.zotonicwww2_guide.navigation[id] as guide %}
    {% for sidebar in sidebars %}
        {% if sidebar.children and sidebar.children != guide.children %}
            <section class="guide-contents">
                <h2>{% if sidebars|length > 1 %}{{ sidebar.id.title }}{% else %}{_ In this section _}{% endif %}</h2>
                <ul class="guide-contents__grid">
                    {% for item in sidebar.children %}
                        <li><a href="{{ item.page_url }}"><span><strong>{{ item.title }}</strong>{% if item.summary %}<span class="guide-contents__summary">{{ item.summary }}</span>{% endif %}</span></a></li>
                    {% endfor %}
                </ul>
            </section>
        {% endif %}
    {% endfor %}
{% endwith %}
