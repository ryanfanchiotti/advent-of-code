import sys
import itertools

def stdin_lines():
    return [l.rstrip('\n') for l in sys.stdin]

def is_sq(x1, y1, x2, y2, cset):
    dx = x1 - x2
    dy = y1 - y2

    x3 = x2 + dy
    y3 = y2 - dx
    x4 = x1 + dy 
    y4 = y1 - dx
    xs = set(((x1, y1), (x2, y2), (x3, y3), (x4, y4)))
    return (x3, y3) in cset and (x4, y4) in cset and len(xs) == 4

def squares(coords):
    count = 0
    cset = set(coords)
    for x1, y1 in coords:
        for x2, y2 in coords:
            count += is_sq(x1, y1, x2, y2, cset)
    # each square gets counted 4 times
    return count // 4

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
