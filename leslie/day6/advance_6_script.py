from pathlib import Path
import math


def lire_texte(chemin):
    return chemin.read_text(encoding="utf-8")


def parser_graphe(texte):
    graphe = {}
    for ligne in texte.strip().splitlines():
        ligne = ligne.strip()
        if not ligne:
            continue
        source, voisins = ligne.split("-", 1)
        a = int(source)
        for v in voisins.split(","):
            b = int(v)
            graphe.setdefault(a, set()).add(b)
            graphe.setdefault(b, set()).add(a)
    return graphe

def reconstruire_grille(graphe): #recontruction avec des coordonnées
    n = math.isqrt(len(graphe))
    assert n % 2 == 1, f"côté {n} pair : pas de lumière au centre exact"
    grille = [[None] * n for _ in range(n)]
    place = set()

    # On prend n'improte quelle coin qui a 2 voisin comme origine
    coin = next(l for l, voisins in graphe.items() if len(voisins) == 2)
    grille[0][0] = coin
    place.add(coin)

    # On longe le bord jusqu'au coin suivant pour déterminer la premiere ligne
    for j in range(1, n):
        precedente = grille[0][j - 1]
        suivante = next(v for v in graphe[precedente]
                        if v not in place and len(graphe[v]) < 4)
        grille[0][j] = suivante
        place.add(suivante)

    # 3. on parcourt ligne par ligne pour construire la grille
    for i in range(1, n):
        for j in range(n):
            au_dessus = grille[i - 1][j]
            (dessous,) = [v for v in graphe[au_dessus] if v not in place]
            grille[i][j] = dessous
            place.add(dessous)

    return grille


def lumiere_centrale(graphe): #la lumière centrale
    grille = reconstruire_grille(graphe)
    milieu = len(grille) // 2
    return grille[milieu][milieu]

def positions_dans_grille(grille):
    return {lumiere: (i, j)
            for i, ligne in enumerate(grille)
            for j, lumiere in enumerate(ligne)}


def soustraire(a, b):
    return (a[0] - b[0], a[1] - b[1])

def ajouter(a, b):
    return (a[0] + b[0], a[1] + b[1])

def produit_vectoriel(a, b):
    return a[0] * b[1] - a[1] * b[0]

def miroir(v):
    return (v[0], -v[1])

def quart_de_tour(v):
    return (-v[1], v[0])

def trouver_placement(positions, cibles, reperes=(1, 2, 3)):
    r1, r2, r3 = reperes
    p1, p2, p3 = positions[r1], positions[r2], positions[r3]
    c1, c2, c3 = cibles[r1], cibles[r2], cibles[r3]

    u, w = soustraire(p2, p1), soustraire(p3, p1)
    U, W = soustraire(c2, c1), soustraire(c3, c1)
    assert produit_vectoriel(u, w) != 0

    avec_miroir = (produit_vectoriel(u, w) > 0) != (produit_vectoriel(U, W) > 0)
    if avec_miroir:
        u = miroir(u)

    # Rotation
    for nb_quarts in range(4):
        if u == U:
            break
        u = quart_de_tour(u)
    else:
        raise ValueError("aucune rotation ne convient")

    def orienter(p):
        v = miroir(p) if avec_miroir else p
        for _ in range(nb_quarts):
            v = quart_de_tour(v)
        return v

    # Translation
    decalage = soustraire(c1, orienter(p1))

    def placer(p):
        return ajouter(orienter(p), decalage)

    assert placer(p2) == c2 and placer(p3) == c3, "les repères ne tombent pas au bon endroit"
    return placer


def coordonnees(graphe, cibles, lumiere):
    positions = positions_dans_grille(reconstruire_grille(graphe))
    placer = trouver_placement(positions, cibles)
    return placer(positions[lumiere])


EXEMPLE = """\
7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3
"""

if __name__ == "__main__":
    graphe_ex = parser_graphe(EXEMPLE)
    assert graphe_ex == {
        4: {9, 1},    9: {4, 2, 6},    2: {9, 5},
        1: {4, 6, 3}, 6: {9, 1, 5, 8}, 5: {2, 6, 7},
        3: {1, 8},    8: {6, 3, 7},    7: {8, 5},
    }
    assert lumiere_centrale(graphe_ex) == 6

    chemin = Path(__file__).parent / "day6.txt"
    graphe = parser_graphe(lire_texte(chemin))
    print("Partie 1 :", lumiere_centrale(graphe))

    cibles_ex = {1: (11, 20), 2: (10, 22), 3: (12, 20)}
    assert coordonnees(graphe_ex, cibles_ex, 7) == (12, 22)

    cibles = {1: (47, 30), 2: (29, 59), 3: (56, 35)}
    x, y = coordonnees(graphe, cibles, 2026)
    print(f"Partie 2 : {x},{y}")





