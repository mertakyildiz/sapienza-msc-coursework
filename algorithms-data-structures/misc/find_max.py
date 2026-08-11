my_list = [1, 2, 666, 223, 12, 564, 22, 0, 1233, 3432, 34, 1]


def find_max(arr):  # linear search for max
    """ compare each value with the other """
    max_val = arr[0]
    for x in arr[1:]:
        if x > max_val:
            max_val = x
    return max_val


print(find_max(my_list))
# Loop runs n - 1 times, and we ignore constant-time ops in asymptotic analysis
# Even if the first element is the largest, the loop still executes n - 1 times
# Time complexity = O(n)  (best = worst)
