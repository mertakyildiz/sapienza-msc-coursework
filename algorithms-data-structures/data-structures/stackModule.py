from linkedListClass import LinkedList


class Stack:

    def __init__(self):
        """ Initialize a stack by creating an empty linked list """
        self.__stack = LinkedList()

    def empty(self):
        """ Delegates the work to the linked list """
        return self.__stack.empty()

    def push(self, val):
        """ Always add to the top in a stack, O(1) time """
        self.__stack.insert_front(val)

    def top(self):
        """ Returns the value at the top of the stack, without removing it """
        return self.__stack.get_head()

    def remove(self):
        """ Removes the top item """
        self.__stack.remove_head()

    def pop(self):
        """ Removes the top element and returns its value"""
        v = self.__stack.get_head()
        self.__stack.remove_head()
        return v

    def size(self):
        """ Returns the length of the stack """
        return self.__stack.get_length()

    def reversed_stack(self, original):
        """ Reversing a stack when keeping original """
        result = Stack()
        temp = Stack()

        while not original.empty():
            val = original.pop()
            result.push(val)
            temp.push(val)

        # restore original
        while not temp.empty():
            original.push(temp.pop())

        return result


if __name__ == "__main__":
    s = Stack()
    s.push(100)  # 100
    s.push(200)  # 200, 100
    s.push(300)  # 300, 200, 100
    print(s.size())
    print(s.top())  # -> 300
    print(s.top())  # -> 300
    print(s.pop())  # 200, 100
    print(s.pop())  # 100
    s.push(12)  # 12, 100
    while not s.empty():
        print(s.pop())