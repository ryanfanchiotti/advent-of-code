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
    possible = ["0"]
    for i in range(3):
        new = []
        for cmd in cmds:
            for num in possible:
                new.append(apply_cmd(num, cmd))
        possible = new
    nums = set(map(int, possible))
    return sum(nums)

def main():
    lines = stdin_lines()
    line = lines[0]
    cmds = line.split()
    ans = possible_nums(cmds)
    print(f"ans = {ans}")

if __name__ == '__main__':
    main()
