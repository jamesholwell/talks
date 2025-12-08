open Retroscope

async {
    
    let! scope = Scope.ConnectDefault
    do! scope.Title($"Last updated {System.DateTime.Now}")
    do! scope.Clear()

    do! Examples.DrawTreeWithLeaves scope
    
} |> Async.RunSynchronously