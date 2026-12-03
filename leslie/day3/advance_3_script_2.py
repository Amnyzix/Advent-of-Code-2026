from pathlib import Path

chemin=Path(__file__).parent/"day3.txt"
lignes= chemin.read_text(encoding="utf-8").splitlines()

#les coordonnée sont de la forme A(i,j) B(i+t, j+s-t)
#                                C(i+s-t, j-t) D(i+s, j+s-2*t) ou 0<=t<=s-1 #car le carré revient à une position initial
#                                 et j-t>=0 car C doit rester dans la carte

def compter_carres(lignes):
    tree_ensemble=set()  ##ensemble pour vérifier la présence de l'arbre
    arbres = [] ##liste des arbres ordonnés
    c=0 #compteur de carré
    nb_operation = 0
    for i, ligne in enumerate(lignes): #pour chaque ligne
        for j, caractere in enumerate(ligne): #pour chaque colonne
            if caractere=="#":
                tree_ensemble.add((i,j))
                arbres.append((i,j))
    for a in range(len(arbres)):
        (ia,ja)= arbres[a]
        for b in range(a+1, len(arbres)):
            (ib,jb)= arbres[b]
            t=ib-ia
            if ja<t:#condition sur la coordonnée en bas à gauche
                break
            s=jb-ja+t
            nb_operation+=1
            if s-t>=1:
                if (ia+s-t,ja-t) in tree_ensemble and (ia+s,ja+s-2*t) in tree_ensemble:
                    c+=1
    return c,nb_operation
print(lignes)
print(compter_carres(lignes))


