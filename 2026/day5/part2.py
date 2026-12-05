import sys
import itertools

def stdin_lines():
    return [l.rstrip('\n') for l in sys.stdin]

def apply_cmd(num, cmd):
    cmd = cmd[1:len(cmd) - 1]
    if cmd[0] == '*':
        n = int(num)
        inp = int(cmd[1:])
        return str(n * inp)
    elif cmd[0] == '/':
        n = int(num)
        inp = int(cmd[1:])
        return str(n // inp)
    elif cmd == 'oct':
        return oct(int(num))[2:]
    elif cmd == 'bksp':
        if len(num) == 1:
            return "0"
        return num[:len(num) - 1]
    elif '->' in cmd:
        pre, post = cmd.split('->')
        return num.replace(pre, post)
    else:
        if num == "0":
            return cmd
        return num + cmd

def possible_nums(cmds):
    # instead of iterating three times, we iterate until a fixed point
    # wooo i love fixed points
    possible = set(["0"])
    while True:
        new = set()
        for cmd in cmds:
            for num in possible:
                nxt = apply_cmd(num, cmd)
                if len(nxt) <= 4:
                    new.add(nxt)
        new = new.union(possible)
        if new.issubset(possible):
            return sum(map(int, possible))
        else:
            possible = new

def main():
    lines = stdin_lines()
    line = lines[0]
    cmds = line.split()
    ans = possible_nums(cmds)
    print(f"ans = {ans}")

if __name__ == '__main__':
    main()
