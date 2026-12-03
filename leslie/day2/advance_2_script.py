way_point={"r": 0, "o": 1, "y": 2, "g": 3, "b": 4, "v": 5}
current_point_indice=0
c=0
with open("day2.txt",encoding="utf-8") as f:
    while True:
        next_point = f.read(1)
        if not next_point:
            break
        if next_point.isspace():
            continue
        next_point_indice = way_point[next_point]
        c+= (  next_point_indice - current_point_indice -1 ) % len(way_point) +1
        current_point_indice = next_point_indice
print(c)
