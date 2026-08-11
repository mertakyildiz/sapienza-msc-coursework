def merge_sort(arr, depth=0):
    indent = "  " * depth  # Visual indentation for recursion levels
    print(f"{indent}merge_sort({arr})")

    if len(arr) <= 1:
        print(f"{indent}Returning {arr} (base case)")
        return arr

    mid = len(arr) // 2
    print(f"{indent}Splitting at index {mid} -> Left: {arr[:mid]}, Right: {arr[mid:]}")

    left = merge_sort(arr[:mid], depth + 1)
    right = merge_sort(arr[mid:], depth + 1)

    merged = merge(left, right, depth)
    print(f"{indent}Merged {left} and {right} -> {merged}")
    return merged


def merge(left, right, depth=0):
    indent = "  " * depth
    print(f"{indent}Merging {left} and {right}")

    result = []
    i = j = 0

    while i < len(left) and j < len(right):
        if left[i] <= right[j]:
            result.append(left[i])
            print(f"{indent}  Taking {left[i]} from left")
            i += 1
        else:
            result.append(right[j])
            print(f"{indent}  Taking {right[j]} from right")
            j += 1

    # Add remaining elements
    while i < len(left):
        result.append(left[i])
        print(f"{indent}  Adding leftover {left[i]} from left")
        i += 1

    while j < len(right):
        result.append(right[j])
        print(f"{indent}  Adding leftover {right[j]} from right")
        j += 1

    return result


merge_sort([7, 3, 9, 2])
