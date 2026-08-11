def get2minmax(L):
    # If list is empty, return 3 Nones
    if not L:
        return None, None, None

    # If list has only one element
    if len(L) == 1:
        return L[0], None, L[0]

    # Now the list has at least two elements
    # First, initialize min1 and min2 based on the first two elements
    if L[0] < L[1]:
        min1 = L[0]
        min2 = L[1]
        max1 = L[1]
    else:
        min1 = L[1]
        min2 = L[0]
        max1 = L[0]

    # Loop through the rest of the list
    for i in range(2, len(L)):
        val = L[i]

        # Check for new minimum
        if val < min1:
            min2 = min1    # old min becomes second min
            min1 = val     # new min found
        elif val < min2 and val != min1:
            min2 = val     # new second min (but must not equal min1)

        # Check for new maximum
        if val > max1:
            max1 = val

    # If all elements are the same, or we didn’t find a real second min
    if min1 == min2:
        min2 = None

    return min1, min2, max1



print(get2minmax([]))
print(get2minmax([5]))
print(get2minmax([3, 1, 4, 1, 5]))
print(get2minmax([7, 7, 7]))
