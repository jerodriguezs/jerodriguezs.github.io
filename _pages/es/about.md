---
lang: es
ref: home
permalink: /es/
title: "Sobre mí"
description: "Economista aplicado. Trabajo en educación, mercado laboral e inferencia causal."
author_profile: true
---

{% include base_path %}

<link rel="stylesheet" href="{{ base_path }}/assets/css/cards.css">

Soy investigador postdoctoral en la Universidad de Oxford. Tengo un doctorado en Economía y Educación de Columbia University. Antes obtuve una licenciatura en Economía y un magíster en Análisis Económico en la Universidad de Chile.

Mi investigación se ubica en la intersección entre la economía de la educación y la economía laboral.
Me interesa especialmente aplicar métodos cuantitativos de inferencia causal para estudiar la segregación y la desigualdad en el sistema educativo. También me interesa usar datos administrativos para entender mejor el impacto de la educación en resultados de largo plazo, como los resultados laborales y la movilidad social.  
Además, estudio los sistemas algorítmicos que apoyan la toma de decisiones y sus consecuencias en equidad y justicia.

## Áreas de investigación

<div class="home-areas">
  <div class="home-area">
    <h3>Educación y desigualdad</h3>
    <p>Segregación, recursos escolares y política docente.</p>
  </div>
  <div class="home-area">
    <h3>Retornos de largo plazo</h3>
    <p>Efectos de la educación en resultados laborales, trayectorias profesionales y movilidad social.</p>
  </div>
  <div class="home-area">
    <h3>Algoritmos y decisiones</h3>
    <p>Herramientas algorítmicas de decisión y sus consecuencias en equidad y justicia.</p>
  </div>
</div>

## Investigación destacada

{% for paper in site.data.featured %}
{% include paper-card.html paper=paper %}
{% endfor %}

<p><a href="{{ base_path }}/es/research/">Toda la investigación &rarr;</a></p>
