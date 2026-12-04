import sys
import itertools

def stdin_lines():
    return [l.rstrip('\n') for l in sys.stdin]

def squares(coords):
    ans = 0
    max_sz = max(max(x, y) for (x, y) in coords)
    cset = set(coords)
    for x, y in coords:
        for i in range(1, max_sz + 1):
            sq_parts = set(((x + i, y), (x + i, y + i), (x, y + i)))
            ans += sq_parts.issubset(cset)
    return ans

def main():
    lines = stdin_lines()
    coords = []
    for (i, row) in enumerate(lines):
        for (j, x) in enumerate(row):
            if x == '#':
                coords.append((i, j))
    ans = squares(coords)
    print(f"ans = {ans}")

if __name__ == '__main__':
    main()
