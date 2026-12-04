import sys

def stdin_lines():
    return [l.rstrip('\n') for l in sys.stdin]

def fit_constr(constr, letter):
    if constr == '?' or letter == '?':
        return True
    return constr == letter

def update_constr(constr, letter):
    if letter == '?':
        return constr
    return letter

def can_work(line, size):
    # ? is a wildcard
    constraints = ['?' for _ in range(size)]
    for i in range(0, len(line), size):
        for j in range(i, min(len(line), i + size)):
            if fit_constr(constraints[j - i], line[j]):
                constraints[j - i] = update_constr(constraints[j - i], line[j])
            else:
                return False
    return True

def min_line_size(line):
    for i in range(1, len(line)):
        if can_work(line, i):
            return i
    return len(line)

def main():
    lines = stdin_lines()
    ans = sum(min_line_size(l) for l in lines)
    print(f"ans = {ans}")

if __name__ == '__main__':
    main()
