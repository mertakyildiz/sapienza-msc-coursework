def russian_peasant(a, b):
    result = 0
    while a > 0:
        if a % 2 == 1:  # if 'a' is odd
            result += b
        a //= 2  # floor division: a = a // 2
        b *= 2
    return result


a = 18
b = 25

print(russian_peasant(a, b))


# We're halving 'a' until it reaches 0. So the number of steps: k = floor(log2(a)) + 1
# Because halving 'a' 'k' times gives a/(2^k) ~ 1. If a = 16, k = 4; loop runs 4 times.
# Time complexity:
# Each iteration does: 1 check (a % 2), one addition (sometimes), two arithmetic ops (a //= 2, b *= 2)
# So total time proportional to: O(loga). Best case = worst case = O(loga)


def log_halving_trace(n):
    steps = 0
    while n > 1:
        print(f"Step {steps}: n = {n}")
        n //= 2
        steps += 1
    print(f"Final Step {steps}: n = {n}")
    return steps


print(log_halving_trace(1024))

