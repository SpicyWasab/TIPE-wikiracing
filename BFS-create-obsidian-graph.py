# une fonction utilitaire pour parser une ligne
def split2(line, sep):
    for i in range(len(line) - 1, 0, -1):
        if(line[i] == sep):
             return [line[:i], line[i+1:]]

def parseCSV(filepath):
    graph = { }
    # on charge le graphe dans la mémoire
    with open(filepath, "r") as file:
        # pour chaque page
        for line in file:
            [page_data, links] = split2(line, ',')
            page_id, page_title = page_data.split(';;;')
            if links == '0 \n':
                links_list = []
            else:
                links_list = links.split(' ')[1].strip().split(';')
            # on l'ajoute au graphe
            graph[page_id] = (page_id, page_title, links_list)
    
    return graph

def safe_filename(nom):
    return nom.replace("/", "∕")

def writeFile(node):
    content = ""
    for id in node[2]:
        content += f"[[{safe_filename(graph[id][1])}]]\n"
    with open(f"../obsidian-graph/{safe_filename(node[1])}.md", "w") as file:
        file.write(content)

def BFS(graph, depart, arrivee):
    # (noeud, distance, parent)
    queue = [(graph[depart], 0, None)]
    visited = { }
    last_id = None;
    while len(queue) != 0:
        (node, depth, parent) = queue.pop(0);
        links = node[2]
        # on enfile ses enfants non parcourus
        for id in links:
            if(id not in visited):
                queue.append((
                    graph[id],
                    depth + 1,
                    (node, depth, parent)))
                visited[id] = True
                last_id = id;
                writeFile(graph[id])
                if(id == arrivee):
                    return queue.pop() # ce qu'on vient d'ajouter
    
    return False

# retourne la liste des identifiants des pages à suivre
def build_path(result):
    path = []
    depth = result[1]

    parent = result
    for i in range(0, depth):
        # on insère le titre de la page parente
        path.insert(0, parent[0][0])
        parent = parent[2]

    return path

depart = '681356'
arrivee = '15021970'

graph = parseCSV("../../GRAPHE2.CSV")
result = BFS(graph, depart, arrivee)

if result == False:
    print("Chemin non existant")
else:
    # print(result)
    path = build_path(result)

    # affichage du résultat
    print(f"Pour aller de {graph[depart][1]} à {graph[arrivee][1]}, il faut cliquer sur...")
    for id in path:
        print(graph[id][1])
    