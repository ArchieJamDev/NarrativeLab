# -----------------------------------------------------------------------------
# NarrativeLab
# A jamovi module for the quantitative analysis of texts as a research
# strategy.
#
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
#
# This file is part of NarrativeLab.
#
# NarrativeLab is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License,
# or (at your option) any later version.
#
# NarrativeLab is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
# See the GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with NarrativeLab.
# If not, see https://www.gnu.org/licenses/.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# The Snowball lists of stop words, in Spanish and in English.
# ES: Las listas Snowball de palabras vacías, en español y en inglés.
#
# Written by data-raw/make_stopwords.R; do not edit by hand. The lists are here because
# jamovi's compiler leaves out the data of every package it puts in the .jmo: in jamovi
# the package stopwords loads but has no list, and asking for one is an error.
#
# ES: Lo escribe data-raw/make_stopwords.R; no editar a mano. Las listas están aquí porque
# el compilador de jamovi deja fuera los datos de todo paquete que incluye en el .jmo: en
# jamovi, el paquete stopwords carga pero no tiene listas, y pedir una da error.
#
# Copyright (c) 2001, Dr Martin Porter
# Copyright (c) 2004,2005, Richard Boulton
# Copyright (c) 2013, Yoshiki Shibukawa
# Copyright (c) 2006-2025, Olly Betts
# All rights reserved.
#
# Redistribution and use in source and binary forms, with or without
# modification, are permitted provided that the following conditions
# are met:
#
#   1. Redistributions of source code must retain the above copyright notice,
#      this list of conditions and the following disclaimer.
#   2. Redistributions in binary form must reproduce the above copyright notice,
#      this list of conditions and the following disclaimer in the documentation
#      and/or other materials provided with the distribution.
#   3. Neither the name of the Snowball project nor the names of its contributors
#      may be used to endorse or promote products derived from this software
#      without specific prior written permission.
#
# THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND
# ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED
# WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
# DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT OWNER OR CONTRIBUTORS BE LIABLE FOR
# ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES
# (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
# LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON
# ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
# (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS
# SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
# -----------------------------------------------------------------------------
.nl_stopword_lists <- list(
    es = strsplit(paste(
        "de la que el en y a los del se las por un para con no una su al lo como m\u00e1s",
        "pero sus le ya o este s\u00ed porque esta entre cuando muy sin sobre tambi\u00e9n",
        "me hasta hay donde quien desde todo nos durante todos uno les ni contra otros ese",
        "eso ante ellos e esto m\u00ed antes algunos qu\u00e9 unos yo otro otras otra",
        "\u00e9l tanto esa estos mucho quienes nada muchos cual poco ella estar estas",
        "algunas algo nosotros mi mis t\u00fa te ti tu tus ellas nosotras vosotros vosotras",
        "os m\u00edo m\u00eda m\u00edos m\u00edas tuyo tuya tuyos tuyas suyo suya suyos",
        "suyas nuestro nuestra nuestros nuestras vuestro vuestra vuestros vuestras esos esas",
        "estoy est\u00e1s est\u00e1 estamos est\u00e1is est\u00e1n est\u00e9 est\u00e9s",
        "estemos est\u00e9is est\u00e9n estar\u00e9 estar\u00e1s estar\u00e1 estaremos",
        "estar\u00e9is estar\u00e1n estar\u00eda estar\u00edas estar\u00edamos",
        "estar\u00edais estar\u00edan estaba estabas est\u00e1bamos estabais estaban estuve",
        "estuviste estuvo estuvimos estuvisteis estuvieron estuviera estuvieras",
        "estuvi\u00e9ramos estuvierais estuvieran estuviese estuvieses estuvi\u00e9semos",
        "estuvieseis estuviesen estando estado estada estados estadas estad he has ha hemos",
        "hab\u00e9is han haya hayas hayamos hay\u00e1is hayan habr\u00e9 habr\u00e1s",
        "habr\u00e1 habremos habr\u00e9is habr\u00e1n habr\u00eda habr\u00edas",
        "habr\u00edamos habr\u00edais habr\u00edan hab\u00eda hab\u00edas hab\u00edamos",
        "hab\u00edais hab\u00edan hube hubiste hubo hubimos hubisteis hubieron hubiera",
        "hubieras hubi\u00e9ramos hubierais hubieran hubiese hubieses hubi\u00e9semos",
        "hubieseis hubiesen habiendo habido habida habidos habidas soy eres es somos sois",
        "son sea seas seamos se\u00e1is sean ser\u00e9 ser\u00e1s ser\u00e1 seremos",
        "ser\u00e9is ser\u00e1n ser\u00eda ser\u00edas ser\u00edamos ser\u00edais",
        "ser\u00edan era eras \u00e9ramos erais eran fui fuiste fue fuimos fuisteis fueron",
        "fuera fueras fu\u00e9ramos fuerais fueran fuese fueses fu\u00e9semos fueseis fuesen",
        "siendo sido tengo tienes tiene tenemos ten\u00e9is tienen tenga tengas tengamos",
        "teng\u00e1is tengan tendr\u00e9 tendr\u00e1s tendr\u00e1 tendremos tendr\u00e9is",
        "tendr\u00e1n tendr\u00eda tendr\u00edas tendr\u00edamos tendr\u00edais",
        "tendr\u00edan ten\u00eda ten\u00edas ten\u00edamos ten\u00edais ten\u00edan tuve",
        "tuviste tuvo tuvimos tuvisteis tuvieron tuviera tuvieras tuvi\u00e9ramos tuvierais",
        "tuvieran tuviese tuvieses tuvi\u00e9semos tuvieseis tuviesen teniendo tenido tenida",
        "tenidos tenidas tened"
    ), " ", fixed = TRUE)[[1]],
    en = strsplit(paste(
        "i me my myself we our ours ourselves you your yours yourself yourselves he him his",
        "himself she her hers herself it its itself they them their theirs themselves what",
        "which who whom this that these those am is are was were be been being have has had",
        "having do does did doing would should could ought i'm you're he's she's it's we're",
        "they're i've you've we've they've i'd you'd he'd she'd we'd they'd i'll you'll",
        "he'll she'll we'll they'll isn't aren't wasn't weren't hasn't haven't hadn't",
        "doesn't don't didn't won't wouldn't shan't shouldn't can't cannot couldn't mustn't",
        "let's that's who's what's here's there's when's where's why's how's a an the and",
        "but if or because as until while of at by for with about against between into",
        "through during before after above below to from up down in out on off over under",
        "again further then once here there when where why how all any both each few more",
        "most other some such no nor not only own same so than too very will"
    ), " ", fixed = TRUE)[[1]]
)
