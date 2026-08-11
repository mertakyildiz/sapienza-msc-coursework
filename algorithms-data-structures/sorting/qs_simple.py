def quick_sort(arr):
    if len(arr) <= 1:
        return arr

    pivot = arr[0]
    print("pivot:", pivot)
    left = [x for x in arr[1:] if x < pivot]
    print("left:", left)
    right = [x for x in arr[1:] if x >= pivot]
    print("right:", right)

    return quick_sort(left) + [pivot] + quick_sort(right)


arr = [10, 7, 8, 5, 9, 1]
print(quick_sort(arr))