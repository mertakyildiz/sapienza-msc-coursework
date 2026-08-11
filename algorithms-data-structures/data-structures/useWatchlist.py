from movieModule import Movie, Watchlist

m1 = Movie("Interstellar", "Christopher Nolan", 2014)
m2 = Movie("Dune", "Denis Villeneuve", 2021)
m3 = Movie("Lotr", "Peter Jackson", 1999)
m4 = Movie("Dunkirk", "Christopher Nolan", 2018)

wl = Watchlist()
wl.add_movie(m1)
wl.add_movie(m2)
wl.add_movie(m3)
wl.add_movie(m4)

m1.mark_watched()

m1.rate_movie(9)
print(m1.get_rating())

print("Unwatched")
for m in wl.list_unwatched():
    print(m)

print(wl.total_movies())

print("Movies of Christopher Nolan:")
for movie in wl.find_by_director("Christopher Nolan"):
    print(movie.get_title())

m2.mark_watched()
m2.rate_movie(7)

print("Rated Movies:")
for movie in wl.list_rated():
    print(movie)

print(wl.get_average_rating())

m2.add_tag("sci-fi")
m2.add_tag("blockbuster")

print(m2.get_tags())
print(m2.has_tag("romance"))

m1.add_tag("sci-fi")

print("Sci-fi movies:")
for movie in wl.find_by_tag("sci-fi"):
    print(movie)

print(wl.director_summary())

print(wl.director_movies())

print(m2.get_tags())

m1.add_tag("action")
m1.add_tag("romance")

m2.remove_tag('blockbuster')
print(m1.get_tags())
print(m2.get_tags())
print(m3.get_tags())
print(m4.get_tags())

print(wl.most_tagged_movie())
