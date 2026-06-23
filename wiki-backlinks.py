#!/usr/bin/python3

# Liste toutes les pages qui linkent vers la page

"""
    get_backlinks.py

    MediaWiki API Demos
    Demo of `Backlinks` module: Get request to list pages which link to a certain page.

    MIT License
"""

import sys
import requests

to_filter = ["Discussion utilisateur", "Discussion modèle", "Aide", "Projet", "Catégorie", "About", "Modèle", "Discussion Projet", "Utilisateur", "Discussion", "Discussion Portail", "Portail", "Utilisatrice", "Wikipédia"]

S = requests.Session()

page_title = sys.argv[1]

URL = "https://fr.wikipedia.org/w/api.php"

PARAMS = {
    "action": "query",
    "format": "json",
    "list": "backlinks",
    # "bltitle": "Portail:Informatique",
    # "bltitle": "Méthode_B",
    # "bltitle": "Automatic_Computing_Engine",
    "bltitle": page_title,
    "blcontinue": "0|0",
    "bllimit": "max"
}

pg_count = 0;

R = S.get(url=URL, params=PARAMS)
DATA = R.json()

blcontinue = "0|0"

BACKLINKS = DATA["query"]["backlinks"]

# print(DATA)

for b in BACKLINKS:
    if b['title'].split(':')[0] in to_filter: continue
    print(b["pageid"], b["title"], sep=";;;")
    pg_count += 1

while "continue" in DATA:
    PARAMS["blcontinue"] = DATA["continue"]["blcontinue"]
    R = S.get(url=URL, params=PARAMS)
    DATA = R.json()
    
    BACKLINKS = DATA["query"]["backlinks"]

    for b in BACKLINKS:
        if b['title'].split(':')[0] in to_filter: continue
        print(b["pageid"], b["title"], sep=";;;")
        pg_count += 1

print(f"{pg_count} pages")
