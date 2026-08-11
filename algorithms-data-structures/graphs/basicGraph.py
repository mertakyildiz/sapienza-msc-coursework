class UndirectedGraph:
    def __init__(self):  # CONSTRUCTOR: builds an empty undirected graph
        self.__vertices = dict()
    #        self._visited = set()

    def add_vertex(self, label):
        '''adds a vertex with label, with an empty edge set. If label already exists, do nothing'''
        if label not in self.__vertices:  # if label exists, do nothing
            self.__vertices[label] = dict()  # new vertex, with empty incident edge set

    def add_edge(self, vertex1, vertex2, weight=1):
        '''adds an edge from vertex1 to vertex2 and from vertex2 to vertex1,
with weight 1 if not specified.
If vertex1 and/or vertex2 do not exist, they are added to the graph.
If edge already exists, its weight is updated'''
        if vertex1 not in self.__vertices:
            self.add_vertex(vertex1)
        if vertex2 not in self.__vertices:
            self.add_vertex(vertex2)
        self.__vertices[vertex1][vertex2] = weight
        self.__vertices[vertex2][vertex1] = weight

    def vertex_exists(self, label):
        '''returns True/False if vertex label exists/not_exists'''
        return label in self.__vertices

    def edge_exists(self, v1, v2):
        '''returns True/False if edge v1,v2 exists/not_exists'''
        # it should be a key v2 in dictionary with key v1
        if v1 not in self.__vertices:
            return False
        else:
            return v2 in self.__vertices[v1]  # key v2 is in the dict representing edges from v1

    #    ALTERNATIVE IMPLEMENTATION (lazy evaluation of "and" helps)
    #    return (v1 in self.__vertices) and (v2 in self.__vertices[v1])

    def get_num_vertices(self):
        return len(self.__vertices)

    def get_num_edges(self):
        m = 0
        for v in self.__vertices:
            m += len(self.__vertices[v])
        return m // 2

    def get_vertices(self):
        return list(self.__vertices.keys())

    def get_edges(self):
        e = []
        for v1 in self.__vertices:
            for v2 in self.__vertices[v1]:
                if [v2, v1] not in e:
                    e.append([v1, v2])
        return e

    def get_total_weight(self):     # exercise
        """returns the sum of edge weights"""
        res = 0
        for v in self.__vertices:   # access to outer dict (vertex)
            for e in self.__vertices[v]:    # access to inner dicts (edges)
                res += self.__vertices[v][e]
        return res

    def get_degree(self, v):    # exercise
        """return the degree of v, None if v does not exist"""
        if v in self.__vertices:
            return len(self.__vertices[v])
        else:
            return None

    def del_vertex(self, v):
        """remove vertex v from the graph. Also removes all edges containing v"""
        if v not in self.__vertices:
            return
        for neighbor in list(self.__vertices[v].keys()):  # remove v from all its neighbors
            del self.__vertices[neighbor][v]
        del self.__vertices[v]  # finally remove v from the graph

    def del_edge(self, x, y):
        """remove edge (x, y) if it exists. Do nothing if x or y or (x,y) do not exist"""
        if x in self.__vertices and y in self.__vertices[x]:
            del self.__vertices[x][y]
        if y in self.__vertices and x in self.__vertices[y]:
            del self.__vertices[y][x]

    def __str__(self):
        res = f"{self.get_num_vertices()} vertices, {self.get_num_edges()} edges\n"
        for v in self.__vertices:
            res += f'{v} adj to {self.__vertices[v]}\n'
        return res

class DirectedGraph(UndirectedGraph):
    # the subclass inherits methods from the superclass
    # we can 'rewrite' (overwriting) some methods and add other methods

    def __init__(self):
        self.__vertices = dict()

    def add_edge(self, vertex1, vertex2, weight=1):
        '''adds an edge from vertex1 to vertex2 and from vertex2 to vertex1,
with weight 1 if not specified.
If vertex1 and/or vertex2 do not exist, they are added to the graph.
If edge already exists, its weight is updated'''
        if vertex1 not in self.__vertices:
            self.add_vertex(vertex1)
        if vertex2 not in self.__vertices:
            self.add_vertex(vertex2)
        self.__vertices[vertex1][vertex2] = weight

    def get_num_edges(self):
        m = 0
        for v in self.__vertices:
            m += len(self.__vertices[v])
        return m


if __name__ == "__main__":
    h = UndirectedGraph()
    g = DirectedGraph()
    h.add_edge(1, 2)
    g.add_edge("x", "y")
    h.add_edge(1, 3)
    h.add_edge(2, 3)
    h.add_edge(2, 4)
    h.add_edge(2, 5)
    h.add_edge(3, 4)
    h.add_edge(3, 5)
    h.add_edge(4, 5)
    print(h)
    print(g)
    print("1 has degree", h.get_degree(1))
    print("2 has degree", h.get_degree(2))
    print("3 has degree", h.get_degree(3))
    print("total weight is: ", h.get_total_weight())