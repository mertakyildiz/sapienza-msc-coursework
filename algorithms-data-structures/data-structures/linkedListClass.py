class Node:
    """implements a node of a linked list"""

    def __init__(self, val, link=None):
        '''builds a new node containing a value. Link parameter is optional, its
value is assumed to be a reference to a node, that is set as successor of the created node'''
        self.__value = val  # private variable storing information
        self.next = link

    def get_value(self):
        '''returns the value stored into the node'''
        return self.__value


class LinkedList:
    '''Implements a linked list. Access is sequential, starting from the head element'''

    def __init__(self):
        '''builds an empty linked list'''
        self.__head = None  # Head keeps a reference to the start of the list
        self.__num_elements = 0

    def empty(self):
        '''returns True if and only if the list is empty'''
        return self.__head is None

    def insert_front(self, val):
        '''creates a new Node and inserts it in front of the list'''
        new_node = Node(val, self.__head)  # a new node containing val and linking to the rest of the list
        self.__head = new_node
        self.__num_elements += 1

    def append(self, val):
        '''creates a new Node and appends it to the end of the list'''
        if self.__head is None:
            self.insert_front(val)
        else:  # self is not empty
            h = self.__head
            while h.next is not None:  # stop scanning before reaching the end
                h = h.next
            # h points now to the last Node
            new_node = Node(val)  # new_node has None in the next field
            h.next = new_node

    def concatenate(self, other_list):
        '''concatenates other_list to the end of the list. Elements in other_list are not copied.
Concatenating a list to itself produces a circular list'''
        if self.__head is None:
            self.__head = other_list.__head
        else:
            n = self.__head
            while n.next is not None:
                n = n.next
            n.next = other_list.__head

    def get_head(self):
        '''returns the first element in the list, if the list is not empty.
Returns None if the list is empty'''
        if self.__head is not None:
            return self.__head.get_value()  # calling method get_value of Node
        else:
            return None

    def remove_head(self):
        '''removes the first element in the list, if the list is not empty'''
        if self.__head is not None:
            self.__head = self.__head.next
            self.__num_elements -= 1

    def get_length(self):
        ''' returns the number of nodes in the list. Returns 0 if the list is empty '''
        count = 0
        current = self.__head
        while current is not None:
            count += 1
            current = current.next
        return count

    def count(self, val):
        ''' returns the number of nodes containing val '''
        count = 0
        current = self.__head
        while current is not None:
            if current.get_value() == val:
                count += 1
            current = current.next
        return count

    def __contains__(self, val):
        '''returns True if and only if the list contains at least one element equal (==) to val'''
        n = self.__head
        while n is not None:
            if n.get_value() == val:
                return True
            n = n.next
        return False

    def remove_val(self, val):
        '''removes from the list the first element equal (==) to val'''
        if self.__head is None:  # empty list, nothing to do
            return

        if self.__head.get_value() == val:  # value is in the head, remove it
            self.__head = self.__head.next
            return

        pred = self.__head
        n = pred.next
        # find the node containing val
        # maintaining a pointer to
        # its predecessor
        while n is not None and n.get_value() != val:
            pred = n
            n = n.next
        if n is not None:
            pred.next = n.next

    def get_list(self):
        '''returns a Python list (array of references) containing all elements in the list.
If list is empty, an empty list [] is returned'''
        res = []
        n = self.__head
        while n is not None:
            res.append(n.get_value())  # Python list append method
            n = n.next  # scan the LinkedList
        return res
