pattern = open('input_day_3.txt', 'r').read()
pattern_test = open("test.txt", 'r').read()

def get_trees_coordinates(pattern):
    list_pattern = pattern.split("\n")
    list_point = []
    dim_x, dim_y = len(list_pattern), len(list_pattern[0]) #can be useful idk
    for i in range(len(list_pattern)):
        line = list_pattern[i]
        for j in range(len(line)):
            if line[j] == "#":
                list_point.append((i, dim_y-j-1))
    return list_point


def last_square_point(A, C, B):
    xA, yA = A
    xB, yB = B #sommet de l'angle droit
    xC, yC = C

    return (xA+xC-xB, yA+yC-yB)


def count_square(list_point):
    list_point_for_calc = list_point

    squares_counter = 0

    while len(list_point_for_calc)>0:

        list_point_checked = []
        current_point = list_point_for_calc.pop(0)
        x,y = current_point
        for point in list_point_for_calc:
            vector = (point[0]-x, point[1] - y)
            orth1 = (-vector[1]+x, vector[0]+ y)
            orth2 = (vector[1]+x, -vector[0]+y)
            print(f"current_point: {current_point}, point: {point}, orth1: {orth1}, orth2: {orth2}")

            last_point = None
            if orth1 in list_point_for_calc:
                last_point = last_square_point(orth1, point,current_point)
                print('has a possible square with orth1', last_point)
            elif orth2 in list_point_for_calc:
                last_point = last_square_point(orth2, point,current_point)
                print('has a possible square with orth2', last_point)

            if last_point in list_point_for_calc:
                    print('SQUARE FOUND', last_point)
                    squares_counter+=1
                    

    return squares_counter/2 #osef j'ai sommeil

list_point = get_trees_coordinates(pattern)
print(count_square(list_point))