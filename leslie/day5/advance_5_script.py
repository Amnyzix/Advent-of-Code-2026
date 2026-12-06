from pathlib import Path
import re

#l'entrée est en str et ressort en str pour la plupart des opérations
def A(entree,a):
    if entree == "0":
        return a
    entree= entree + a
    return entree

def A_multiplie(entree,a):
    entree = int(entree) * int(a)
    return str(entree)

def A_factorise(entree,a):
    if a=="0":
        return entree
    entree= int(entree)//int(a)
    return str(entree)

def A_remplace_B(entree,a , b):
    entree = str(entree).replace(str(a), str(b))
    return str(int(entree))

def oct(entree):
    entree = format(int(entree), "o")
    return entree

def bksp(entree):
    s=str(entree)
    if len(s)>1:
        return s[:-1]
    return "0"

def pattern_matching(entree, texte):

    m = re.fullmatch(r"(\d+)",texte)
    if m:
        return A(entree,m.group(1))

    m = re.fullmatch(r"\*(\d+)",texte)
    if m:
        return  A_multiplie(entree,m.group(1))

    m = re.fullmatch(r"/(\d+)",texte)
    if m:
        return  A_factorise(entree,m.group(1))

    m = re.fullmatch(r"(\d+)->(\d+)",texte)
    if m:
        return  A_remplace_B(entree,m.group(1), m.group(2))

    if texte == "oct":
        return  oct(entree)

    if texte == "bksp":
        return  bksp(entree)

    raise ValueError(f"boutton inconnue: {texte}")


def lire_boutons_texte(texte):
    return re.findall(r"\[([^\]]+)\]", texte)

def lire_boutons(chemin):
    return lire_boutons_texte(chemin.read_text(encoding="utf-8"))

def nombres_atteignables(boutons, appuis_max=None, max_chiffres=None):
    atteints = {"0"}
    niveau = {"0"}
    appuis = 0
    while niveau and (appuis_max is None or appuis < appuis_max):
        suivant = set()
        for valeur in niveau:
            for bouton in boutons:
                suivant.add(appuyer(valeur, bouton, max_chiffres))
        niveau = suivant - atteints    # seulement les nouvelles valeurs
        atteints |= niveau
        appuis += 1
    return atteints

def appuyer(valeur, bouton, max_chiffres=None):
    resultat = pattern_matching(valeur, bouton)
    if max_chiffres is not None and len(resultat) > max_chiffres:
        return valeur          # trop de chiffres : le bouton ne fait rien
    return resultat

if __name__ == "__main__":
    assert A("0","3") == "3"
    assert A("3","3") == "33"

    assert A_multiplie("0","0") == "0"
    assert A_multiplie("0","5") == "0"
    assert A_multiplie("123","11") == "1353"

    assert A_factorise("16","7") == "2"

    assert A_remplace_B("101","1", "8")=="808"

    assert oct("173")=="255"

    assert bksp("26")=="2"
    assert bksp("2")=="0"
    assert bksp("0")=="0"

    assert pattern_matching("0","3") == "3"
    assert pattern_matching("3","3") == "33"

    assert pattern_matching("0","*0") == "0"
    assert pattern_matching("0","*5") == "0"
    assert pattern_matching("123","*11") == "1353"

    assert pattern_matching("16","/7") == "2"

    assert pattern_matching("101","1->8") == "808"

    assert pattern_matching("173","oct") == "255"

    assert pattern_matching("26","bksp") == "2"
    assert pattern_matching("2","bksp") == "0"
    assert pattern_matching("0","bksp") == "0"

    test = "[9] [*9] [/2] [1->9] [oct] [bksp]\n"
    assert lire_boutons_texte(test) == ["9", "*9", "/2", "1->9", "oct", "bksp"]
    assert lire_boutons_texte("[12->34]\n[/7] [*11]") == ["12->34", "/7", "*11"]

    chemin = Path(__file__).parent / "day5.txt"
    boutons = lire_boutons(chemin)

    print("Partie 1 :", sum(int(v) for v in nombres_atteignables(boutons, appuis_max=3)))
    print("Partie 2 :", sum(int(v) for v in nombres_atteignables(boutons, max_chiffres=4)))


