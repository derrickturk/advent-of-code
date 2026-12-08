import sys

from typing import TextIO

def expect_prefix(s: str, prefix: str) -> str:
    if not s.startswith(prefix):
        raise ValueError(f'expected {prefix}, found {s}')
    return s.removeprefix(prefix)

def parse(stream: TextIO) -> tuple[str, int, int]:
    match list(stream):
        case [seed, start, length]:
            seed = expect_prefix(seed, 'Seed: ').rstrip()
            start = expect_prefix(start, 'Password start: ').rstrip()
            length = expect_prefix(length, 'Password length: ').rstrip()
            return (seed, int(start), int(length))
        case _:
            pass
    raise ValueError('bad input')

def password(seed: str, start: int, length: int) -> str:
    n = 0
    while len(seed) < start + length:
        seed += seed[n:n + n + 1][::-1]
        n += 1
    return seed[start - 1:start - 1 + length]

def main() -> int:
    seed, start, length = parse(sys.stdin)
    print(seed)
    print(start)
    print(length)
    print(password(seed, start, length))
    return 0

if __name__ == '__main__': 
    sys.exit(main())
