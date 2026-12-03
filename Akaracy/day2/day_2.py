#---------Part 1------------------------------------
d = {'r':0 , 'o':1, 'y': 2, 'g': 3, 'b': 4, 'v': 5}

input_test = ['obbvb', 'roygbv', 'vbgyor', 'vvvvvv']
input_path = open('input_day_2.txt', 'r').read().strip()


def calc_dist(input_string):
    dist = 0
    prev_step = 0

    for i in input_string:
        diff = d[i] - prev_step
        if diff>0:
            dist+=diff
        elif diff<0:
            dist += 6+diff
        else:
            dist+=6
        prev_step = d[i]
        # print(dist)
    return dist

# for i in input_test:
#     print(calc_dist(i))

# print(calc_dist(input_path))

#---------Part 2------------------------------------

def reorder_path(input_string):
    order = 'roygbv'
    counter = {'r':0, 'o':0, 'y': 0, 'g': 0, 'b': 0, 'v': 0}
    for i in input_string:
        if i in counter:
            counter[i] += 1
        else:
            counter[i] = 1

    new_string = ''

    current_color_id = 0

    while len(input_string)>len(new_string):

        current_color = order[-current_color_id]

        if counter[current_color]>0:
            new_string+= current_color
            counter[current_color]-=1
        else:
            current_color_id+=1
            if current_color_id>5:
                current_color_id = 0

    return new_string

test_path = input_path
test_reorder = reorder_path(test_path)
test_dist = calc_dist(test_reorder)

print(test_path)
print(test_reorder)
print(test_dist)
