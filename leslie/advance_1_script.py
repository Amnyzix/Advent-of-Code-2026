from collections import Counter
dic_freq = Counter()
with open("day1.txt", encoding="utf-8") as f:
    for line in f:
        if line.strip():
            nb=int(line)
            dic_freq[nb]+=1
l= []
for _ in range(3):
    if dic_freq:
        m= max(dic_freq.items(), key= lambda p : p[1])
        l.append(m)
        dic_freq.pop(m[0])
print(l)