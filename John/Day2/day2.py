chaine = "roygbv"

def lire_fichier(file):
    if not file :
        return "Aucun fichier !"
    fichier = open(file, "r")
    liste = fichier.read()
    fichier.close()
    return liste

def move(chaine, liste):
    i=1
    j=0
    distance = 1
    while (i < len(chaine)+1):
        if (chaine[i] == liste[j]):
            j+=1
            if (j == len(liste)):
                break
        if (i == len(chaine)-1):
            chaine += "roygbv"
        distance += 1
        i+=1
    return distance

def compare_greater_distance(chaine, caractere):
    distances = []
    position = [i for i, c in enumerate(chaine) if c == caractere]
    for pos in position:
        for i, c in enumerate(chaine): 
            if i!=pos:
                distance = abs(pos + i)
                distances.append((c, distance))
    distances.sort(key=lambda x: x[1], reverse=True)
    return distances

def rearrange(chaine, liste):
    tempChaine = chaine
    newListe = ""

    compteur = liste.count("r")
    newListe += "r"*compteur
    liste = liste.replace("r", "")
    caracteres = compare_greater_distance(tempChaine, "r")

    while liste != "" :
        for car, distance in caracteres :
            if car in liste :
                compteur = liste.count(car)
                newListe += car*compteur
                liste = liste.replace(car, "")
                caracteres = compare_greater_distance(tempChaine, car)
                break
    return newListe

def test():
    liste = lire_fichier("input.txt")
    newListe = rearrange(chaine, liste)
    distance = move(chaine, newListe)
    print("A robot program has travel a total distance of : ", distance)

def main():
    test()

main()