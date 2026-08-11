class Number_set:   # we define class Number_set
    """This class manages a set of numeric elements.
    The following operations are supported:
    - inserting an element
    - giving the number of elements in the set,
    - giving the sum of elements in the set,
    - giving the average value of elements in the set,
    - ask whether the set is empty,
    - reset the set to empty
    - get the maximum inserted value
    - get the number of positive values (> 0)
    - get the number of positive values (< 0)
    - giving the sum of squares of elements in the set,
    - giving the variance of the elements in the set.
"""

    def __init__(self):  # constructor, builds an object (empty set)
        """creates an object representing an empty set"""
        # define the "internal state" of the object. Variables inside each object. Information hiding with __
        self.__num = 0  # variable to store how many numbers were added
        self.__sum = 0  # variable to store the sum of all added numbers
        self.__max = None  # variable to store the maximum added value
        self.__min = None  # variable to store the minimum added value
        self.__pos_count = 0  # variable to store the positive number of values
        self.__neg_count = 0  # variable to store the negative number of values
        self.__squares_sum = 0  # variable to store the sum of squares of the elements

    def add(self, val):  # modifier adds a new element to the set
        """adds item val to the set of numbers"""
        # update the internal status
        self.__num += 1
        self.__sum += val
        self.__squares_sum += val**2
        if self.__num == 1 or val > self.__max:
            self.__max = val
        if self.__num == 1 or val < self.__min:
            self.__min = val
        if val > 0:
            self.__pos_count += 1
        elif val < 0:
            self.__neg_count += 1

    def reset(self):  # modifier, restores the initial condition (empty set)
        """resets object to the empty set"""
        self.__num = 0
        self.__sum = 0
        self.__max = None
        self.__min = None
        self.__pos_count = 0
        self.__neg_count = 0
        self.__squares_sum = 0

    def get_num(self):  # accessor, returns how many numbers have been added
        """returns the number of inserted items"""
        return self.__num

    def get_sum(self):  # accessor, returns the sum of elements
        """returns the sum of inserted items"""
        return self.__sum

    def empty(self):
        """returns True if it is an empty set, False otherwise"""
        if self.__num == 0:
            return True
        else:
            return False

    def get_avg(self):  # accessor, returns the average of added elements
        """returns the average of inserted items"""
        if self.__num == 0:
            return None
        else:
            return self.__sum / self.__num

    def get_max(self):  # accessor
        """returns the maximum item inserted to the set. Returns None if the set is empty"""
        return self.__max

    def get_min(self):  # accessor
        """returns the minimum item inserted to the set. Returns None if the set is empty"""
        return self.__min

    def get_pos_count(self):  # accessor
        """returns the number of positive items in the set. Returns None if the set is empty"""
        return self.__pos_count

    def get_neg_count(self):  # accessor
        """returns the number of negative items in the set. Returns None if the set is empty"""
        return self.__neg_count

    def get_squares_sum(self):  # accessor
        """returns the squared sum of items. Returns None is the set is empty"""
        return self.__squares_sum

    def get_variance(self):  # accessor
        """returns the sample variance of the inserted items. Returns None if fewer than 2 items."""
        if self.__num < 2:
            return None
        return (self.__squares_sum - (self.__sum ** 2) / self.__num) / (self.__num - 1)
