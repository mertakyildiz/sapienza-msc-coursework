from week10.numModule import Number_set

a = Number_set()   # create an object of class Number_set
                   # running the __init__ method, that implicitly returns a new object
b = Number_set()   # create another object of class Number_set
print(b.get_avg()) # object "b", executes its "get_avg" function
a.add(10)          # object "a", executes its "add" function
a.add(100)         # object "a", executes its "add" function
b.add(-56)         # object "b", executes its "add" function
b.add(-4)          # object "b", executes its "add" function
print("a max", a.get_max())
print("a min", a.get_min())
print("b min", b.get_min())
print("a average", a.get_avg())
print("b nums", b.get_num())
print("b max", b.get_max())
print("a positive count", a.get_pos_count())
print("a negative count", a.get_neg_count())
print("b positive count", b.get_pos_count())
print("b negative count", b.get_neg_count())
print("a sum of squares", a.get_squares_sum())
print("b sum of squares", b.get_squares_sum())


##########################################################
#         add here this call                             #
#                                                        #
# var = b.get_variance()                                 #
# print("b's variance is", var)                          #
#                                                        #
# and modify the Number_set class definition accordingly #
var = b.get_variance()
print("b's variance is", var)
##########################################################