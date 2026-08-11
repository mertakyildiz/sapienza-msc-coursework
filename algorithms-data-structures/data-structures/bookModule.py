class Book:
    """ implement the Book class. """

    def __init__(self, title, author, year):
        self.__title = title
        self.__author = author
        self.__year = year
        self.__is_checked_out = False

    def get_author(self):
        return self.__author

    def get_title(self):
        return self.__title

    def get_year(self):
        return self.__year

    def check_out(self):
        self.__is_checked_out = True

    def return_book(self):
        self.__is_checked_out = False

    def is_available(self):
        return not self.__is_checked_out

    def __str__(self):
        """ defines how this object looks like when its printed """
        return f"{self.__title} by {self.__author} ({self.__year})"


class Library:

    def __init__(self):
        self.__books = []

    def add_book(self, book):
        self.__books.append(book)

    def total_books(self):
        return len(self.__books)

    def list_available(self):
        return [book for book in self.__books if book.is_available()]

    def find_by_author(self, author):
        return [book for book in self.__books if book.get_author() == author]

    def remove_book(self, title):
        for book in self.__books:
            if book.get_title() == title:
                self.__books.remove(book)   # remove() is built-in method for lists
                break
