from collections import Counter
from functools import reduce
import sys

def stdin_lines():
    return [l.rstrip('\n') for l in sys.stdin]

def mul_top_three(xs):
    c = Counter(xs)
    ys = [(v, k) for k, v in c.items()]
    ys.sort(reverse = True)
    keys = [k for (_, k) in ys][0:3]
    return reduce(lambda x, y: x * y, keys)
        
def main():
    ints = map(int, stdin_lines())
    ret = mul_top_three(ints)
    print(f"ans = {ret}")

if __name__ == '__main__':
    main()
