package trivializer

// Vertices, and edges that are 2-element subsets of those vertices. A loop is not an edge.

object Graph:
  opaque type Graph[A] = (FiniteSet.Set[A], FiniteSet.Set[FiniteSet.Set[A]])

  given [A: Ordering]: Ordering[Graph[A]] with
    def compare(left: Graph[A], right: Graph[A]): Int =
      val byVertices = summon[Ordering[FiniteSet.Set[A]]].compare(left.vertices, right.vertices)
      if byVertices != 0 then byVertices
      else summon[Ordering[FiniteSet.Set[FiniteSet.Set[A]]]].compare(left.edges, right.edges)

  def tryOf[A: Ordering](
      vertices: FiniteSet.Set[A],
      edges: FiniteSet.Set[FiniteSet.Set[A]]
  ): Option[Graph[A]] =
    val edgesFit = edges.toList.forall(edge => edge.cardinality == 2 && edge.isSubset(vertices))
    if edgesFit then Some((vertices, edges)) else None

  private def parts[A](
      graph: Graph[A]
  ): (FiniteSet.Set[A], FiniteSet.Set[FiniteSet.Set[A]]) = graph

  extension [A](graph: Graph[A])
    def vertices: FiniteSet.Set[A] =
      val (vertices, _) = parts(graph)
      vertices

    def edges: FiniteSet.Set[FiniteSet.Set[A]] =
      val (_, edges) = parts(graph)
      edges

    def neighbors(vertex: A)(using Ordering[A]): Option[FiniteSet.Set[A]] =
      if !vertices.contains(vertex) then None
      else
        Some(edges.toList.foldLeft(FiniteSet.empty[A]) { (acc, edge) =>
          if !edge.contains(vertex) then acc
          else
            edge.toList.foldLeft(acc) { (acc, other) =>
              if summon[Ordering[A]].equiv(other, vertex) then acc else acc.insert(other)
            }
        })

    def degree(vertex: A)(using Ordering[A]): Option[Int] =
      if !vertices.contains(vertex) then None
      else
        val incident = edges.filter(edge => edge.contains(vertex))
        Some(Enumeration.count(incident))

    def tryWalk(steps: Sequence.Sequence[A])(using Ordering[A]): Option[Sequence.Sequence[A]] =
      def linked(current: A, rest: List[A]): Boolean =
        rest match
          case Nil => true
          case next :: tail =>
            val step = FiniteSet.empty[A].insert(current).insert(next)
            edges.contains(step) && linked(next, tail)

      val letters = steps.toList
      if letters.nonEmpty && letters.forall(vertices.contains) && linked(letters.head, letters.tail) then
        Some(steps)
      else None

    def reachable(start: A)(using Ordering[A]): Option[FiniteSet.Set[A]] =
      if !vertices.contains(start) then None
      else
        def walk(frontier: List[A], seen: FiniteSet.Set[A]): FiniteSet.Set[A] =
          frontier match
            case Nil => seen
            case current :: rest =>
              if seen.contains(current) then walk(rest, seen)
              else walk(neighbors(current).get.toList ++ rest, seen.insert(current))

        Some(walk(List(start), FiniteSet.empty[A]))

    def isConnected(using Ordering[A]): Boolean =
      vertices.toList match
        case Nil        => true
        case start :: _ => reachable(start).get.equal(vertices)

    def isTree(using Ordering[A]): Boolean =
      isConnected && Enumeration.count(edges) + 1 == Enumeration.count(vertices)

    def isForest(using Ordering[A]): Boolean =
      Enumeration.count(edges) + Enumeration.count(components(graph).blocks) == Enumeration.count(vertices)

  def relabel[A: Ordering](
      graph: Graph[A],
      mapping: Function.Function[A, A]
  ): Option[Graph[A]] =
    def imageOf(set: FiniteSet.Set[A]): Option[FiniteSet.Set[A]] =
      set.toList.foldLeft(Option(FiniteSet.empty[A])) { (acc, vertex) =>
        acc match
          case None => None
          case Some(images) =>
            mapping(vertex) match
              case Some(image) => Some(images.insert(image))
              case None        => None
      }

    imageOf(graph.vertices).flatMap { vertices =>
      val edges = graph.edges.toList.foldLeft(Option(FiniteSet.empty[FiniteSet.Set[A]])) { (acc, edge) =>
        acc match
          case None => None
          case Some(built) =>
            imageOf(edge) match
              case Some(image) => Some(built.insert(image))
              case None        => None
      }
      edges.flatMap(built => tryOf(vertices, built))
    }

  def isIsomorphism[A: Ordering](
      mapping: Function.Function[A, A],
      source: Graph[A],
      target: Graph[A]
  ): Boolean =
    relabel(source, mapping) match
      case Some(image) => image.vertices.equal(target.vertices) && image.edges.equal(target.edges)
      case None        => false

  def isomorphisms[A: Ordering](
      source: Graph[A],
      target: Graph[A]
  ): FiniteSet.Set[Function.Function[A, A]] =
    Enumeration.bijections(source.vertices, target.vertices).filter { mapping =>
      isIsomorphism(mapping, source, target)
    }

  def automorphisms[A: Ordering](graph: Graph[A]): FiniteSet.Set[Function.Function[A, A]] =
    isomorphisms(graph, graph)

  def vertexOrbit[A: Ordering](graph: Graph[A], vertex: A): Option[FiniteSet.Set[A]] =
    if !graph.vertices.contains(vertex) then None
    else
      Some(automorphisms(graph).toList.foldLeft(FiniteSet.empty[A]) { (acc, mapping) =>
        acc.insert(mapping(vertex).get)
      })

  def edgeOrbit[A: Ordering](
      graph: Graph[A],
      edge: FiniteSet.Set[A]
  ): Option[FiniteSet.Set[FiniteSet.Set[A]]] =
    if !graph.edges.contains(edge) then None
    else
      Some(automorphisms(graph).toList.foldLeft(FiniteSet.empty[FiniteSet.Set[A]]) { (acc, mapping) =>
        val image = edge.toList.foldLeft(FiniteSet.empty[A])((set, vertex) => set.insert(mapping(vertex).get))
        acc.insert(image)
      })

  def relabelings[A: Ordering](graph: Graph[A]): FiniteSet.Set[Graph[A]] =
    Enumeration.bijections(graph.vertices, graph.vertices).toList.foldLeft(FiniteSet.empty[Graph[A]]) {
      (acc, mapping) =>
        relabel(graph, mapping) match
          case Some(image) => acc.insert(image)
          case None        => acc
    }

  def canonical[A: Ordering](graph: Graph[A]): Graph[A] =
    relabelings(graph).toList.min

  def sameUnlabeled[A: Ordering](left: Graph[A], right: Graph[A]): Boolean =
    val leftCanonical = canonical(left)
    val rightCanonical = canonical(right)
    leftCanonical.vertices.equal(rightCanonical.vertices) && leftCanonical.edges.equal(rightCanonical.edges)

  def allGraphs[A: Ordering](vertices: FiniteSet.Set[A]): FiniteSet.Set[Graph[A]] =
    vertices.kSubsets(2).power.toList.foldLeft(FiniteSet.empty[Graph[A]]) { (acc, edges) =>
      tryOf(vertices, edges) match
        case Some(graph) => acc.insert(graph)
        case None        => acc
    }

  def edgeGraph[A: Ordering](
      vertices: FiniteSet.Set[A]
  ): Function.Function[FiniteSet.Set[FiniteSet.Set[A]], Graph[A]] =
    val pairs = vertices.kSubsets(2).power.toList.foldLeft(
      FiniteSet.empty[(FiniteSet.Set[FiniteSet.Set[A]], Graph[A])]
    ) { (acc, edges) =>
      acc.insert((edges, tryOf(vertices, edges).get))
    }
    Function.tryOfRelation(Relation.ofPairs(pairs)).get

  def census[A: Ordering](vertices: FiniteSet.Set[A]): FiniteSet.Set[Graph[A]] =
    allGraphs(vertices).toList.foldLeft(FiniteSet.empty[Graph[A]]) { (acc, graph) =>
      acc.insert(canonical(graph))
    }

  def connectedCensus[A: Ordering](vertices: FiniteSet.Set[A]): FiniteSet.Set[Graph[A]] =
    census(vertices).filter(_.isConnected)

  def treeCensus[A: Ordering](vertices: FiniteSet.Set[A]): FiniteSet.Set[Graph[A]] =
    census(vertices).filter(_.isTree)

  def canonicalTrees[A: Ordering](vertices: FiniteSet.Set[A]): FiniteSet.Set[Graph[A]] =
    labeledTrees(vertices).toList.foldLeft(FiniteSet.empty[Graph[A]]) { (acc, tree) =>
      acc.insert(canonical(tree))
    }

  def degreeSequence[A: Ordering](graph: Graph[A]): Sequence.Sequence[Int] =
    graph.vertices.toList.foldRight(Sequence.empty[Int]) { (vertex, acc) =>
      Sequence.cons(graph.degree(vertex).get, acc)
    }

  def sortedDegreeSequence[A: Ordering](graph: Graph[A]): Sequence.Sequence[Int] =
    degreeSequence(graph).toList.sorted.foldRight(Sequence.empty[Int])(Sequence.cons)

  def flags[A: Ordering](graph: Graph[A]): FiniteSet.Set[(A, FiniteSet.Set[A])] =
    graph.edges.toList.foldLeft(FiniteSet.empty[(A, FiniteSet.Set[A])]) { (acc, edge) =>
      edge.toList.foldLeft(acc)((acc, vertex) => acc.insert((vertex, edge)))
    }

  def complement[A: Ordering](graph: Graph[A]): Graph[A] =
    tryOf(graph.vertices, graph.vertices.kSubsets(2).difference(graph.edges)).get

  def isSelfComplementary[A: Ordering](graph: Graph[A]): Boolean =
    sameUnlabeled(graph, complement(graph))

  def selfComplementary[A: Ordering](vertices: FiniteSet.Set[A]): FiniteSet.Set[Graph[A]] =
    allGraphs(vertices).filter(graph => isSelfComplementary(graph))

  def selfComplementaryCensus[A: Ordering](vertices: FiniteSet.Set[A]): FiniteSet.Set[Graph[A]] =
    selfComplementary(vertices).toList.foldLeft(FiniteSet.empty[Graph[A]]) { (acc, graph) =>
      acc.insert(canonical(graph))
    }

  def complementing[A: Ordering](graph: Graph[A]): FiniteSet.Set[Function.Function[A, A]] =
    isomorphisms(graph, complement(graph))

  def edgeHalves[A: Ordering](
      graph: Graph[A]
  ): Function.Function[Tagged[FiniteSet.Set[A], FiniteSet.Set[A]], FiniteSet.Set[A]] =
    val tagged = FiniteSet.sum(graph.edges, complement(graph).edges)
    val pairs = tagged.toList.foldLeft(
      FiniteSet.empty[(Tagged[FiniteSet.Set[A], FiniteSet.Set[A]], FiniteSet.Set[A])]
    ) { (acc, tag) =>
      val edge = tag match
        case Tagged.Left(edge)  => edge
        case Tagged.Right(edge) => edge
      acc.insert((tag, edge))
    }
    Function.tryOfRelation(Relation.ofPairs(pairs)).get

  def edgeOrbits[A: Ordering](
      graph: Graph[A],
      mapping: Function.Function[A, A]
  ): FiniteSet.Set[FiniteSet.Set[FiniteSet.Set[A]]] =
    def image(edge: FiniteSet.Set[A]): FiniteSet.Set[A] =
      edge.toList.foldLeft(FiniteSet.empty[A])((set, vertex) => set.insert(mapping(vertex).get))

    def orbit(start: FiniteSet.Set[A]): FiniteSet.Set[FiniteSet.Set[A]] =
      def walk(current: FiniteSet.Set[A], seen: FiniteSet.Set[FiniteSet.Set[A]]): FiniteSet.Set[FiniteSet.Set[A]] =
        if seen.contains(current) then seen
        else walk(image(current), seen.insert(current))

      walk(start, FiniteSet.empty)

    graph.vertices.kSubsets(2).toList.foldLeft(FiniteSet.empty[FiniteSet.Set[FiniteSet.Set[A]]]) { (acc, edge) =>
      acc.insert(orbit(edge))
    }

  def mapOrbit[A: Ordering](mapping: Function.Function[A, A], start: A): FiniteSet.Set[A] =
    def walk(current: A, seen: FiniteSet.Set[A]): FiniteSet.Set[A] =
      if seen.contains(current) then seen
      else walk(mapping(current).get, seen.insert(current))

    walk(start, FiniteSet.empty)

  def induced[A: Ordering](graph: Graph[A], chosen: FiniteSet.Set[A]): Option[Graph[A]] =
    if !chosen.isSubset(graph.vertices) then None
    else tryOf(chosen, graph.edges.filter(edge => edge.isSubset(chosen)))

  def component[A: Ordering](graph: Graph[A], vertex: A): Option[Graph[A]] =
    graph.reachable(vertex).flatMap(reached => induced(graph, reached))

  def components[A: Ordering](graph: Graph[A]): Partition.Partition[A] =
    val blocks = graph.vertices.toList.foldLeft(FiniteSet.empty[FiniteSet.Set[A]]) { (acc, vertex) =>
      acc.insert(graph.reachable(vertex).get)
    }
    Partition.tryOf(graph.vertices, blocks).get

  def card[A: Ordering](graph: Graph[A], vertex: A): Option[Graph[A]] =
    if !graph.vertices.contains(vertex) then None
    else induced(graph, graph.vertices.remove(vertex))

  // Every card is moved onto the vertices left when the greatest one is dropped, so cards can be compared.
  def deck[A: Ordering](graph: Graph[A]): Multiset.Multiset[Graph[A]] =
    val all = graph.vertices.toList
    all.foldLeft(Multiset.empty[Graph[A]]) { (acc, vertex) =>
      val cut = card(graph, vertex).get
      val pairs = cut.vertices.toList.zip(all.init).foldLeft(FiniteSet.empty[(A, A)])((set, pair) => set.insert(pair))
      val slide = Function.tryOfRelation(Relation.ofPairs(pairs)).get
      acc.add(canonical(relabel(cut, slide).get))
    }

  def ontoCanonical[A: Ordering](
      graph: Graph[A]
  ): Function.Function[Function.Function[A, A], Function.Function[A, A]] =
    val chosen = isomorphisms(graph, canonical(graph)).toList.min
    val pairs = automorphisms(graph).toList.foldLeft(
      FiniteSet.empty[(Function.Function[A, A], Function.Function[A, A])]
    ) { (acc, automorphism) =>
      acc.insert((automorphism, chosen.compose(automorphism).get))
    }
    Function.tryOfRelation(Relation.ofPairs(pairs)).get

  private def inverseMap[A: Ordering](mapping: Function.Function[A, A]): Function.Function[A, A] =
    val pairs = Relation.pairs(Function.relation(mapping)).toList.foldLeft(FiniteSet.empty[(A, A)]) { (acc, pair) =>
      acc.insert((pair._2, pair._1))
    }
    Function.tryOfRelation(Relation.ofPairs(pairs)).get

  def orbitSection[A: Ordering](
      graph: Graph[A]
  ): Function.Function[Graph[A], Function.Function[A, A]] =
    val pairs = relabelings(graph).toList.foldLeft(FiniteSet.empty[(Graph[A], Function.Function[A, A])]) {
      (acc, image) => acc.insert((image, isomorphisms(graph, image).toList.min))
    }
    Function.tryOfRelation(Relation.ofPairs(pairs)).get

  def orbitSplit[A: Ordering](
      graph: Graph[A]
  ): Function.Function[Function.Function[A, A], (Graph[A], Function.Function[A, A])] =
    val section = orbitSection(graph)
    val pairs = Enumeration.bijections(graph.vertices, graph.vertices).toList.foldLeft(
      FiniteSet.empty[(Function.Function[A, A], (Graph[A], Function.Function[A, A]))]
    ) { (acc, mapping) =>
      val image = relabel(graph, mapping).get
      val toward = section(image).get
      val leftover = inverseMap(toward).compose(mapping).get
      acc.insert((mapping, (image, leftover)))
    }
    Function.tryOfRelation(Relation.ofPairs(pairs)).get

  def pruferEncode[A: Ordering](graph: Graph[A]): Option[Sequence.Sequence[A]] =
    if !graph.isTree then None
    else if graph.vertices.cardinality < 2 then Some(Sequence.empty[A])
    else
      def step(
          vertices: FiniteSet.Set[A],
          edges: FiniteSet.Set[FiniteSet.Set[A]],
          built: List[A]
      ): List[A] =
        if vertices.cardinality == 2 then built.reverse
        else
          val leaf = vertices.toList.find { vertex =>
            edges.toList.count(edge => edge.contains(vertex)) == 1
          }.get
          val edge = edges.toList.find(edge => edge.contains(leaf)).get
          val neighbor = edge.toList.find(vertex => !summon[Ordering[A]].equiv(vertex, leaf)).get
          step(vertices.remove(leaf), edges.remove(edge), neighbor :: built)

      val letters = step(graph.vertices, graph.edges, Nil)
      Some(letters.foldRight(Sequence.empty[A])(Sequence.cons))

  def pruferDecode[A: Ordering](
      vertices: FiniteSet.Set[A],
      word: Sequence.Sequence[A]
  ): Option[Graph[A]] =
    val letters = word.toList
    if vertices.cardinality < 2 then
      if letters.isEmpty then tryOf(vertices, FiniteSet.empty[FiniteSet.Set[A]]) else None
    else if letters.length + 2 != vertices.cardinality || !letters.forall(vertices.contains) then None
    else
      val same = summon[Ordering[A]].equiv
      val degrees = vertices.toList.map(vertex => (vertex, 1 + letters.count(letter => same(letter, vertex))))
      def take(
          code: List[A],
          degrees: List[(A, Int)],
          edges: FiniteSet.Set[FiniteSet.Set[A]]
      ): FiniteSet.Set[FiniteSet.Set[A]] =
        code match
          case Nil =>
            val last = degrees.filter((_, degree) => degree == 1).map((vertex, _) => vertex)
            edges.insert(FiniteSet.empty[A].insert(last.head).insert(last.tail.head))
          case symbol :: rest =>
            val leaf = degrees.filter((_, degree) => degree == 1).map((vertex, _) => vertex).min
            val next = degrees.map { (vertex, degree) =>
              if same(vertex, leaf) || same(vertex, symbol) then (vertex, degree - 1) else (vertex, degree)
            }
            take(rest, next, edges.insert(FiniteSet.empty[A].insert(leaf).insert(symbol)))

      tryOf(vertices, take(letters, degrees, FiniteSet.empty))

  def labeledTrees[A: Ordering](vertices: FiniteSet.Set[A]): FiniteSet.Set[Graph[A]] =
    if vertices.cardinality < 2 then
      FiniteSet.singleton(tryOf(vertices, FiniteSet.empty[FiniteSet.Set[A]]).get)
    else
      val length = vertices.cardinality - 2
      Sequence.words(vertices, length).toList.foldLeft(FiniteSet.empty[Graph[A]]) { (acc, word) =>
        pruferDecode(vertices, word) match
          case Some(tree) => acc.insert(tree)
          case None       => acc
      }

  private def imageSet[A: Ordering, B: Ordering](
      mapping: Function.Function[A, B],
      set: FiniteSet.Set[A]
  ): Option[FiniteSet.Set[B]] =
    set.toList.foldLeft(Option(FiniteSet.empty[B])) { (acc, vertex) =>
      acc match
        case None => None
        case Some(images) =>
          mapping(vertex) match
            case Some(image) => Some(images.insert(image))
            case None        => None
    }

  def tryHomomorphism[A: Ordering, B: Ordering](
      mapping: Function.Function[A, B],
      source: Graph[A],
      target: Graph[B]
  ): Option[Function.Function[A, B]] =
    val verticesLand = imageSet(mapping, source.vertices) match
      case Some(images) => images.isSubset(target.vertices)
      case None         => false
    val edgesLand = source.edges.toList.forall { edge =>
      imageSet(mapping, edge) match
        case Some(image) => image.cardinality == 2 && target.edges.contains(image)
        case None        => false
    }
    if verticesLand && edgesLand then Some(mapping) else None

  def homomorphisms[A: Ordering, B: Ordering](
      source: Graph[A],
      target: Graph[B]
  ): FiniteSet.Set[Function.Function[A, B]] =
    Enumeration.functions(source.vertices, target.vertices).filter { mapping =>
      tryHomomorphism(mapping, source, target).isDefined
    }

  def image[A: Ordering, B: Ordering](
      mapping: Function.Function[A, B],
      source: Graph[A],
      target: Graph[B]
  ): Option[Graph[B]] =
    tryHomomorphism(mapping, source, target).flatMap { accepted =>
      imageSet(accepted, source.vertices).flatMap { vertices =>
        val edges = source.edges.toList.foldLeft(Option(FiniteSet.empty[FiniteSet.Set[B]])) { (acc, edge) =>
          acc match
            case None => None
            case Some(built) =>
              imageSet(accepted, edge) match
                case Some(image) => Some(built.insert(image))
                case None        => None
        }
        edges.flatMap(built => tryOf(vertices, built))
      }
    }

  def endomorphisms[A: Ordering](graph: Graph[A]): FiniteSet.Set[Function.Function[A, A]] =
    homomorphisms(graph, graph)

  def isRetraction[A: Ordering](mapping: Function.Function[A, A], graph: Graph[A]): Boolean =
    tryHomomorphism(mapping, graph, graph) match
      case None => false
      case Some(_) =>
        val images = graph.vertices.toList.foldLeft(FiniteSet.empty[A]) { (acc, vertex) =>
          acc.insert(mapping(vertex).get)
        }
        images.toList.forall(vertex => mapping(vertex).contains(vertex))

  def complete[A: Ordering](vertices: FiniteSet.Set[A]): Graph[A] =
    tryOf(vertices, vertices.kSubsets(2)).get

  def edgePreimage[A: Ordering, B: Ordering](
      source: Graph[A],
      mapping: Function.Function[A, B],
      edge: FiniteSet.Set[B]
  ): FiniteSet.Set[FiniteSet.Set[A]] =
    source.edges.filter { sourceEdge =>
      imageSet(mapping, sourceEdge) match
        case Some(image) => image.equal(edge)
        case None        => false
    }

  def product[A: Ordering, B: Ordering](left: Graph[A], right: Graph[B]): Graph[(A, B)] =
    val vertices = FiniteSet.product(left.vertices, right.vertices)
    val edges = vertices.kSubsets(2).filter { candidate =>
      val ends = candidate.toList
      val leftEdge = FiniteSet.empty[A].insert(FiniteSet.fst(ends.head)).insert(FiniteSet.fst(ends.tail.head))
      val rightEdge = FiniteSet.empty[B].insert(FiniteSet.snd(ends.head)).insert(FiniteSet.snd(ends.tail.head))
      leftEdge.cardinality == 2 && rightEdge.cardinality == 2
        && left.edges.contains(leftEdge)
        && right.edges.contains(rightEdge)
    }
    tryOf(vertices, edges).get

  def leftProjection[A: Ordering, B: Ordering](graph: Graph[(A, B)]): Function.Function[(A, B), A] =
    val pairs = graph.vertices.toList.foldLeft(FiniteSet.empty[((A, B), A)]) { (acc, vertex) =>
      acc.insert((vertex, FiniteSet.fst(vertex)))
    }
    Function.tryOfRelation(Relation.ofPairs(pairs)).get

  def rightProjection[A: Ordering, B: Ordering](graph: Graph[(A, B)]): Function.Function[(A, B), B] =
    val pairs = graph.vertices.toList.foldLeft(FiniteSet.empty[((A, B), B)]) { (acc, vertex) =>
      acc.insert((vertex, FiniteSet.snd(vertex)))
    }
    Function.tryOfRelation(Relation.ofPairs(pairs)).get

  def pair[A: Ordering, B: Ordering, C: Ordering](
      left: Function.Function[A, B],
      right: Function.Function[A, C]
  ): Option[Function.Function[A, (B, C)]] =
    val built = Relation.pairs(Function.relation(left)).toList.foldLeft(Option(FiniteSet.empty[(A, (B, C))])) {
      (acc, couple) =>
        acc match
          case None => None
          case Some(pairs) =>
            right(couple._1) match
              case Some(image) => Some(pairs.insert((couple._1, (couple._2, image))))
              case None        => None
    }
    built.flatMap(pairs => Function.tryOfRelation(Relation.ofPairs(pairs)))
