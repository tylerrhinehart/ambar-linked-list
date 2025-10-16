// remove nth item from end: 3rd
// 1 -> 2 -> 3 -> 4 -> 5

type LinkedList<'T> = 
  | Node of 'T * LinkedList<'T>
  | Empty

let listLength linkedList =
  let rec loop current count =
    match current with
      | Empty -> count
      | Node(_, next) -> loop next (count + 1)
  
  loop linkedList 0

let removeItem linkedList indexFromEndToRemove =
  let rec loop currentItem currentIndex indexToRemove =
    match currentItem with
      | Empty -> Empty
      | Node(value, next) when currentIndex = indexToRemove -> loop next (currentIndex + 1) indexToRemove
      | Node(value, next) -> Node(value, loop next (currentIndex + 1) indexToRemove)

  let indexToRemove = listLength linkedList - indexFromEndToRemove
  loop linkedList 0 indexToRemove 



let testList = Node(1, Node(2, Node(3, Node(4, Node(5, Empty)))))
let newList = removeItem testList 3

// just for formatting the output
let toListValues linkedList =
  let rec loop acc l =
    match l with
    | Empty -> List.rev acc
    | Node(v, next) -> loop (v::acc) next
  loop [] linkedList

let formatLinkedList linkedList =
  match toListValues linkedList with
  | [] -> "null"
  | xs -> String.concat " -> " (List.map string xs)

printfn "%s" (formatLinkedList newList)