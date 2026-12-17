file = input("enter filename:")
acc = 2026
with open(file) as f:
  for x in f:
    x = x[5:]
    if "if" in x:
      x = x.strip() + " else acc"
    acc = eval(x)
print(acc)