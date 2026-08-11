# A1: Compare each pair → Brute-force
def brute_dupl(A):
    for i in range(n):
        for j in range(i+1, n):
            if A[i] == A[j]:
                return True


# worst case: O(n^2)
# best case: O(1) - constant (if duplicates found early)



'''A.sort()
for i in range(n - 1):
    if A[i] == A[i + 1]:
        return True
'''

# Sort then check neighbors
# sorting: O(nlogn)
# scan: O(n)
# total: O(nlogn)