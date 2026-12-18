case class Vec(x: Int, y: Int)

val s = io.Source.fromFile("inputs/2024/day15test.txt").getLines()

val g = s.takeWhile(!_.isBlank).map(_.toCharArray).toArray

val directions = s.drop(1).flatMap(l => l.map(c => c match
	case '>' => Vec(1, 0)
	case '<' => Vec(-1, 0) 
	case 'v' =>	Vec(0, 1) 
	case '^' => Vec(0, -1)
))

// Returns true if move successful
def move(from: Vec, direction: Vec): Boolean =
	val next = Vec(from.x + direction.x, from.y + direction.y)
	if g(next.y)(next.x) == '#' then
		false
	else if g(next.y)(next.x) == '.' then
		true
	else
		if move(next, direction) then
			 sg(next.y).update(next.x, g(from.y)(from.x))

val botPos = Vec(
	g.indexWhere(l => l.contains('@')),
	g(g.indexWhere(l => l.contains('@'))).indexWhere(c => c == '@')
)


