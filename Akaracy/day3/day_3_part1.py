pattern = open('input_day_3.txt', 'r').read()
pattern_test = open("test.txt", 'r').read()

def make_matrice_from_pattern(pattern):
    list_pattern = pattern.split("\n")
    matrice = []
    for line in list_pattern:
        lines_to_append = []
        for char in line:
            if char == "#":
                lines_to_append.append(1)
            else:
                lines_to_append.append(0)
        matrice.append(lines_to_append)
    return matrice

def count_square(matrice):

    squares_counter = 0
    
    for i in range(len(matrice)-1):
        line = matrice[i]

        if sum(line)>1:
            coordinates =[]
            for j in range(len(line)) :
                if line[j] ==1:
                    coordinates.append(j)


            while len(coordinates)>1:
                y = coordinates.pop(0)
                
                for y2 in coordinates:
                    distance = y2-y

                    if i+distance < len(matrice):
                        if matrice[i+distance][y]==1 and matrice[i+distance][y2]==1:
                            squares_counter+=1
    return squares_counter
                

matrice = make_matrice_from_pattern(pattern)
print(count_square(matrice))