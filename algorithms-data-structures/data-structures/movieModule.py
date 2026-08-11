class Movie:
    def __init__(self, title, director, year):
        self.__title = title
        self.__director = director
        self.__year = year
        self.__is_watched = False
        self.__rating = None
        self.__tags = []

    def get_title(self):
        return self.__title

    def get_director(self):
        return self.__director

    def get_year(self):
        return self.__year

    def get_rating(self):
        return self.__rating

    def is_watched(self):
        return self.__is_watched

    def mark_watched(self):
        self.__is_watched = True

    def add_tag(self, tag):
        self.__tags.append(tag)

    def remove_tag(self, tag):
        if tag in self.__tags:
            self.__tags.remove(tag)
            print(f"Tag '{tag}' was removed.")
        else:
            print(f"No such tag as {tag}.")

    def get_tags(self):
        return self.__tags

    def has_tag(self, tag):
        return tag in self.__tags

    def rate_movie(self, rating):
        if isinstance(rating, int) and 1 <= rating <= 10:
            self.__rating = rating
        else:
            print(f"Warning: Rating {rating} is invalid. Must be an integer between 1 and 10")

    def __str__(self):
        return f"{self.__title} by {self.__director} ({self.__year})"


class Watchlist:
    def __init__(self):
        self.__watchlist = []

    def add_movie(self, movie):
        self.__watchlist.append(movie)

    def get_average_rating(self):
        total = 0
        count = 0

        for movie in self.__watchlist:
            if movie.is_watched() and movie.get_rating() is not None:
                total += movie.get_rating()
                count += 1

        if count == 0:
            return None
        return total / count

    def list_unwatched(self):
        return [movie for movie in self.__watchlist if not movie.is_watched()]

    def list_rated(self):
        return [movie for movie in self.__watchlist if movie.get_rating() is not None]

    def find_by_director(self, director):
        return [movie for movie in self.__watchlist if movie.get_director() == director]

    def total_movies(self):
        return len(self.__watchlist)

    def find_by_tag(self, tag):
        return [movie for movie in self.__watchlist if tag in movie.get_tags()]
    # or [if movie.has_tag(tag)]

    def most_tagged_movie(self):
        if not self.__watchlist:
            return None

        most_tags = 0
        most_tagged = None

        for movie in self.__watchlist:
            num_tags = len(movie.get_tags())
            if num_tags > most_tags:
                most_tags = num_tags
                most_tagged = movie.get_title()

        return most_tagged

    def director_summary(self):
        summary = {}

        for movie in self.__watchlist:
            director = movie.get_director()
            if director in summary:
                summary[director] += 1
            else:
                summary[director] = 1

        return summary

    def director_movies(self):
        summary = {}

        for movie in self.__watchlist:
            director = movie.get_director()
            if director in summary:
                summary[director].append(movie.get_title())
            else:
                summary[director] = [movie.get_title()]

        return summary
