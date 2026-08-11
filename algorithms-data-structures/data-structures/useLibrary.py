from exercises.bookModule import Book, Library

b1 = Book("1984", "George Orwell", 1949)
b2 = Book("Brave New World", "Aldous Huxley", 1932)
b3 = Book("The Hobbit", "J.R.R. Tolkien", 1937)

lib = Library()
lib.add_book(b1)
lib.add_book(b2)
lib.add_book(b3)

b1.check_out()
print(b1)

print("Total books:", lib.total_books())
print("Available books:")
for book in lib.list_available():
    print(book)

print("\nBooks by Tolkien:")
for book in lib.find_by_author("J.R.R. Tolkien"):
    print(book)