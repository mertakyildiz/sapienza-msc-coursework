def find_max(A):
    M = A[0]                      # 1 op
    for i in range(1, len(A)):    # n-1 iterations
        if A[i] > M:              # 1 comparison per iteration
            M = A[i]              # 0 or 1 assignments
    return M


# Best case = Worst case = 𝑂(𝑛)
# Because the loop runs 𝑛 − 1 times regardless of input

# Total operation count (exact form):
# Every loop iteration includes: comparison, loop increment, and possibly an assignment
# Comparisons: n - 1
# Assignment: at most n - 1, but often fewer
# Final step: return M -> 1 operation

# T(n)=1+(n−1)⋅(1 compare + 1 loop increment + [0 or 1] assign)
# In asymptotic analysis, we drop constants: T(n) = Θ(n)
