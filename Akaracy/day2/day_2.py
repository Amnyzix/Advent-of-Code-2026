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

print(calc_dist(input_path))