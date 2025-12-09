open Retroscope
open Retroscope.SVG

type Tree =
    | Trunk of Tree
    | Branch of Tree * Tree
    | Leaf
    
let smallTree = Trunk (
        Branch (Leaf, Leaf)
    )

let makeTree height =
    let rec build h =
        match h with
        | 1 -> Leaf
        | n -> Branch (build (n - 1), build (n - 1))
    
    Trunk (build height)



let show tree =
    let rec loop tree =
        match tree with
        | Trunk t -> "Trunk" + loop t
        | Branch (l, r) -> "Branch" + loop l + loop r
        | Leaf -> "Leaf"
    loop tree |> printfn "%s"

makeTree 3 |> show



let stringify tree =
    let rec loop tree =
        match tree with
        | Trunk t -> "Trunk" :: loop t
        | Branch (l, r) -> "Branch" :: loop l @ loop r
        | Leaf -> ["Leaf"]

    loop tree
    
let show2 = stringify >> String.concat "\n" >> printfn "%s"
makeTree 3 |> show2



let stringify2 tree =
    let arrow depth = String.replicate depth "| "
    let rec loop tree depth =
        match tree with
        | Trunk t -> "Trunk" :: loop t (depth + 1)
        | Branch (l, r) -> arrow depth + "Branch" :: loop l (depth + 1) @ loop r (depth + 1)
        | Leaf -> [ arrow depth + "Leaf"]

    loop tree 0
    
let show3 = stringify2 >> String.concat "\n" >> printfn "%s"
makeTree 3 |> show3



let stringify3 tree =
    let rec arrow depth =
        match depth with
        | 1 -> "└─"
        | _ -> "│ " + arrow (depth - 1)
        
    let rec loop tree depth =
        match tree with
        | Trunk t -> "Trunk" :: loop t (depth + 1)
        | Branch (l, r) -> arrow depth + "Branch" :: loop l (depth + 1) @ loop r (depth + 1)
        | Leaf -> [ arrow depth + "Leaf"]

    loop tree 0   
   
let show4 = stringify3 >> String.concat "\n" >> printfn "%s"
makeTree 5 |> show4


async {
    let! scope = Scope.ConnectDefault
    do! scope.Clear()

    let draw (tree : Tree) =
        let rec loop x y t =
            match t with
            | Leaf -> [circle x y 4 |> withFill "#0a0" |> scope.Draw]
            | Branch (l, r) ->
                (line x y (x - 10) (y + 50) |> withStroke "#9b0" |> withStrokeWidth 4 |> scope.Draw)
                :: (line x y (x + 10) (y + 50) |> withStroke "#9b0" |> withStrokeWidth 4 |> scope.Draw)
                :: loop (x - 10) (y + 50) l
                @ loop (x + 10) (y + 50) r
            | Trunk t ->
                (line x y x (y + 10) |> withStroke "#9b0" |> withStrokeWidth 6 |> scope.Draw)
                :: loop x (y + 10) t
            
        loop 512 512 tree
        
    do! makeTree 10 |> draw |> Async.Parallel |> Async.Ignore
} |> Async.RunSynchronously
  


async {
    let! scope = Scope.ConnectDefault
    do! scope.Clear()

    do! Examples.DrawTreeWithLeaves scope
    
} |> Async.RunSynchronously