my_list = [1, 2, 666, 223, 12, 564, 22, 0, 1233, 3432, 34, 1]


def has_duplicates(arr):
    """ pythonic way to find the duplicates """
    return len(set(arr)) != len(arr)


print(has_duplicates(my_list))


def has_duplicates_brute_force(lst):
    """ brute force approach """
    n = len(lst)
    for i in range(n):
        for j in range(i + 1, n):
            if lst[i] == lst[j]:
                return True
    return False


print(has_duplicates_brute_force(my_list))

# worst-case time complexity = O(n^2)
# (n-1) + (n-2) + (n-3) ...  + 1 = n(n-1)/2
