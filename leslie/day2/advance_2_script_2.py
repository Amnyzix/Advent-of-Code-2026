way_point=["r", "o", "y", "g", "b", "v"]
frequency={couleur: 0 for couleur in way_point}
c=0
with open("day2.txt",encoding="utf-8") as f:
    while True:
        next_point = f.read(1)
        if not next_point:
            break
        if next_point.isspace():
            continue
        frequency[next_point]+=1
current_point_indice = 0
n=len(way_point)
for k in range(len(way_point)):
    couleur_actuel=way_point[-k]
    if frequency[couleur_actuel]!=0:
        next_point_indice = -k % n
        c+= (frequency[couleur_actuel] -1)*n
        c+= (  next_point_indice - current_point_indice -1 ) % n +1
        current_point_indice = next_point_indice
print(c)
