input = []

with open('input_day_1.txt','r') as f:
    input = [int(line.strip()) for line in f]

d = {}

for i in input:
    if i in d:
        d[i] += 1
    else:
        d[i] = 1

#-------que Min
# res_value = []
# while len(res_value)<3:
#     max = 0
#     key = ''
#     for keys in d:
#         if max<d[keys]:
#             max = d[keys]
#             key = keys
#     d.pop(key)
#     res_value.append(key)

# res = res_value[0]*res_value[1]*res_value[2]
# print(res_value)
# print(res)

#---------pour le min et le max... 
#---------modifie le d de base donc à effacer pour tester les autres solutions
res_value_max = []
res_value_min = []
while len(res_value_max)<3:
    list_d = list(d.items())
    id_min = min(list_d, key= lambda x: x[1])[0]
    id_max = max(list_d, key=lambda x: x[1])[0]
    res_value_max.append(id_max)
    res_value_min.append(id_min)
    d.pop(id_min)
    d.pop(id_max)

res_1 = res_value_max[0]*res_value_max[1]*res_value_max[2]
res_2= res_value_min[0]*res_value_min[1]*res_value_min[2]

print(res_value_max)
print(res_1)
print(res_value_min)
print(res_2)
