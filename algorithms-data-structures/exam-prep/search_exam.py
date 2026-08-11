def linear_search(lst, k):
    last_index = -1
    for i in range(len(lst)):
        if lst[i] == k:
            last_index = i
    return last_index


l = [1, 2, 3, 4, 5, 2, 23, 21, 2, 32]
print(linear_search(l, 4))


def binary_search(L, k):
    low = 0
    high = len(L) - 1
    result = -1

    while low <= high:
        mid = (low + high) // 2

        if L[mid] == k:
            result = mid
            low = mid + 1
        elif L[mid] < k:
            low = mid + 1
        else:
            high = mid - 1

    return result


print(binary_search([1, 2, 4, 4, 4, 5, 6], 4))
print(binary_search([1, 2, 3, 5], 4))
print(binary_search([2, 2, 2, 2, 2], 2))