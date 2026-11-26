---
lang: es
ref: research
title: "Investigación"
permalink: /es/research/
---

{% include base_path %}

<link rel="stylesheet" href="{{ base_path }}/assets/css/cards.css">

## Publicaciones

{% for paper in site.data.research.publications %}
{% include paper-card.html paper=paper %}
{% endfor %}

## Documentos de trabajo e investigación en curso

{% for paper in site.data.research.working_papers %}
{% include paper-card.html paper=paper %}
{% endfor %}
