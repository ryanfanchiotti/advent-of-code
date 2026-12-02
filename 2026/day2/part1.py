import sys

def stdin_lines():
    return [l.rstrip('\n') for l in sys.stdin]

def distance(letters):
    pos = {'r': 0, 'o': 1, 'y': 2, 
           'g': 3, 'b': 4, 'v': 5}
    total = 0
    cur = pos['r']
    for letter in letters:
        nxt = pos[letter]
        if nxt > cur:
            total += nxt - cur
        elif nxt < cur:
            total += nxt + len(pos) - cur
        else:
            total += len(pos)
        cur = nxt
    return total

def main():
    l = stdin_lines()
    letters = l[0]
    ans = distance(letters)
    print(f"ans = {ans}")

if __name__ == '__main__':
    main()