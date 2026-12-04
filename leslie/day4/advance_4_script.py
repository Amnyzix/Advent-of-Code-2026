from pathlib import Path

def taille_paterne_ligne(ligne): #ligne est une chaine de caractère
    taille_paterne=0
    n=len(ligne)
    for p in range(1,n+1): #p la taille possible du paterne
        if p_estvalide(ligne,p):
            return p

def p_estvalide(ligne, p):
    premiere = [None] * p      # première couleur connue de la colonne du paterne
    for i in range(len(ligne)):
        couleur = ligne[i]
        col = i % p
        if couleur == "?":
            continue
        if premiere[col]== None:
            premiere[col]=couleur
        else:
            if premiere[col]!=couleur:
                return False
    return True

def truncate_ligne(ligne): #on enlève les ? au début et à la fin ils ne servent à rien
    l= ligne.strip("?")
    if l == "":
        return "o"
    return l

def taille_paterne_ligne_allege(ligne):
    return taille_paterne_ligne(truncate_ligne(ligne))

def lecture_fichier(chemin):
    lignes=chemin.read_text(encoding="utf-8").splitlines()
    return lignes

def lecture_fichier_une_ligne(chemin):
    contenu=chemin.read_text(encoding="utf-8")
    une_ligne = contenu.replace("\n", "")
    return une_ligne

def nombre_instruction_lignes(lignes):
    c=0
    for ligne in lignes:
        c+=taille_paterne_ligne(ligne)
    return c

def nombre_instruction_fichier(chemin):
    return nombre_instruction_lignes(lecture_fichier(chemin))

def nombre_instruction_une_ligne_fichier(chemin):
    return taille_paterne_ligne(lecture_fichier_une_ligne(chemin))

if __name__ == "__main__":


    chemin =Path(__file__).parent/"day4.txt"
    print(nombre_instruction_fichier(chemin))
    print(nombre_instruction_une_ligne_fichier(chemin))