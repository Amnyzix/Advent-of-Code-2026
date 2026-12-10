def lire_fichier(file):
    if not file :
        return "Aucun fichier !"
    liste = []
    fichier = open(file, "r")
    for ligne in fichier : 
        liste.append(int(ligne))
    fichier.close()
    return liste

def occurence(liste) : 
    valeurs = []
    frequence = []

    for i in liste :
        if i not in valeurs :
            valeurs.append(i)
            frequence.append(1)
        else :
            index = valeurs.index(i)
            frequence[index] += 1
    return valeurs, frequence

def repetitions(valeurs, frequence) :
    top3 = []
    for i in range(3):
        min = float("inf")
        position = -1
        for j in range(len(frequence)) :
            if frequence[j] != -1 and frequence[j] < min :
                min = frequence[j]
                position = j
        if position != -1 :
            top3.append(valeurs[position])
            frequence[position] = -1
    return top3

def produit(top3) :
    produit = 1
    for n in top3 :
        produit = produit * n
    return produit

def test():
    nombres = lire_fichier("input.txt")
    valeurs, frequence = occurence(nombres)
    top3 = repetitions(valeurs, frequence)
    res = produit(top3)
    print("produit = ", res)
    return res

def main():
    test()

main()

