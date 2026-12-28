<details class="sidebar-menu" open>
    <summary>{{ sidebar.id.title }}</summary>
    <nav aria-label="{{ sidebar.id.title }}">
        <ul>
            {% for item, path, action in sidebar.items %}
                {% if item %}
                    <li{% if item|member:sidebar.trail %} class="in-trail"{% endif %}>
                        <a href="{{ item.page_url }}"{% if item == id %} aria-current="page"{% endif %}>{{ item.short_title|default:item.title }}</a>
                    {% if action == `down` %}<ul>{% else %}</li>{% endif %}
                {% else %}
                    </ul></li>
                {% endif %}
            {% endfor %}
        </ul>
    </nav>
</details>
