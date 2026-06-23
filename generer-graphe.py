#!/usr/bin/python3
import sys
import requests

session = requests.Session()

dict_univers = {}

# on charge la liste des liens
with open(sys.argv[1], 'r') as file:
    # pour chaque ligne du fichier
    for line in file:
        # on affiche la ligne
        args = line.split(';;;')
        if len(args) != 2: continue
        [id, nom] = args
        dict_univers[id] = nom[:-1];

# suite du code après cette longue fonction
def ecrire_liens(id):
    url = "https://fr.wikipedia.org/w/api.php"
    params = {
        "action": "query",
        "format": "json",
        "pageids": id,
        "generator": "links",
        "gpllimit": "max"
    }

    response = session.get(url=url, params=params)
    data = response.json()
    
    # quand une page n'existe pas parce qu'entre le moment 
    # où j'ai généré la liste et le moment où je génère le
    # graphe l'une des 14 000 pages a été supprimée...
    if "query" not in data: return
    
    pages = data["query"]["pages"]
    
    pagelist = []

    for key, val in pages.items():
        # si l'id de la page est négatif
        # (lien pointe vers une page non existante) on l'ignore
        if key[0] == '-': continue
        # on l'ignore également si il n'appartient pas au portail de l'informatique
        if str(val['pageid']) not in dict_univers:
            continue
        pagelist.append(str(val['pageid']))

    while "continue" in data:
        params["gplcontinue"] = data["continue"]["gplcontinue"]
        response = session.get(url=url, params=params)
        data = response.json()
        pages = data["query"]["pages"]
        for key, val in pages.items():
            # si l'id de la page est négatif
            # (lien pointe vers une page non existante) on l'ignore
            if key[0] == '-': continue
            # on l'ignore également si il n'appartient pasau portail de l'informatique
            if str(val['pageid']) not in dict_univers:
                continue
            pagelist.append(str(val['pageid']))

    print(len(pagelist), ';'.join(pagelist))

# maintenant, pour chaque page du portail...
for cle, val in dict_univers.items():
    # on écrit son id et son nom sur une ligne
    print(cle + ";;;" + val, end=',')
    ecrire_liens(cle)
