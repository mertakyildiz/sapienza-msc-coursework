def quickSort(arr, low, high, depth=0):
    indent = "  " * depth  # Indentation to visualize recursion depth
    if low < high:
        print(f"{indent}QuickSort called on {arr[low:high+1]}")

        pi = partition(arr, low, high, depth)

        print(f"{indent}Pivot positioned at index {pi}, value: {arr[pi]}")
        print(f"{indent}Array after partition: {arr}\n")

        quickSort(arr, low, pi - 1, depth + 1)
        quickSort(arr, pi + 1, high, depth + 1)
    elif low == high:
        print(f"{indent}Single element subarray: {arr[low:high+1]} → no sorting needed.")
    else:
        print(f"{indent}Invalid or empty subarray: {arr[low:high+1]}")


def partition(arr, low, high, depth):
    indent = "  " * depth
    pivot = arr[high]
    print(f"{indent}Partitioning with pivot {pivot} from subarray {arr[low:high+1]}")

    i = low - 1
    for j in range(low, high):
        print(f"{indent}  Comparing {arr[j]} < {pivot}")
        if arr[j] < pivot:
            i += 1
            arr[i], arr[j] = arr[j], arr[i]
            print(f"{indent}  → Swapped {arr[i]} and {arr[j]} → {arr}")

    arr[i + 1], arr[high] = arr[high], arr[i + 1]
    print(f"{indent}  → Moved pivot to correct position → {arr}")
    return i + 1


arr = [7, 3, 9, 1, 5]
quickSort(arr, 0, len(arr) - 1)
