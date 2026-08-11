class DynamicStack:
    def __init__(self, initial_size=4):
        self.capacity = initial_size
        self.stack = [None] * self.capacity
        self.top = 0

    def push(self, item):
        if self.top == self.capacity:
            # Stack is full -> double capacity
            new_capacity = self.capacity * 2
            new_stack = [None] * new_capacity
            for i in range(self.capacity):
                new_stack[i] = self.stack[i]
            self.stack = new_stack
            self.capacity = new_capacity

        # add item to the stack
        self.stack[self.top] = item
        self.top += 1

    def pop(self):
        if self.top == 0:
            raise IndexError("Pop from empty stack")

        self.top -= 1
        item = self.stack[self.top]
        return item

    def __str__(self):
        return str(self.stack[:self.top])


s = DynamicStack(2)
s.push(10)
s.push(20)
print(s)
s.push(30)
print(s)
print(s.pop())
print(s.pop())
print(s)

