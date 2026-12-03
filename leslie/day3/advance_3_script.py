from pathlib import Path

chemin=Path(__file__).parent/"day3.txt"
lignes= chemin.read_text(encoding="utf-8").splitlines()

def compter_carres(lignes):
    tree_ensemble=set()  ##ensemble pour vérifier la présence de l'arbre
    colonnes_par_ligne = [[] for _ in lignes] ##liste des colonnes avec un arbre sur la ligne
    c=0 #compteur de carré
    nb_tests = 0
    for i, ligne in enumerate(lignes): #pour chaque ligne
        for j, caractere in enumerate(ligne): #pour chaque colonne
            if caractere=="#":
                tree_ensemble.add((i,j))
                colonnes_par_ligne[i].append(j)

    for i, ligne in enumerate(lignes): #pour chaque ligne
        nbr_colonne=len(colonnes_par_ligne[i])
        for a in  range(nbr_colonne): #sommet en haut à gauche
            for b in range(a+1,nbr_colonne): #sommet en haute à droite
                nb_tests += 1
                j,k= colonnes_par_ligne[i][a],colonnes_par_ligne[i][b]
                cote = k- j
                ligne_bas= i+cote
                if ligne_bas>=len(lignes):
                    break
                if (ligne_bas,j) in tree_ensemble and (ligne_bas,k) in tree_ensemble:
                    c+=1
    return c,nb_tests

print(compter_carres(lignes))


