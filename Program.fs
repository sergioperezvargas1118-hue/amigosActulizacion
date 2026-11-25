open System

let ancho = Console.BufferWidth

let mostrarMensaje (mensaje: string) x y color =
    Console.SetCursorPosition(x, y)
    Console.ForegroundColor <- color
    mensaje |> Console.Write


let mostrarMensajeCentrado (mensaje: string) y color =
    let x = (ancho - mensaje.Length) / 2
    mostrarMensaje mensaje x y color



type Amigo = {
    Nombre: string
    Email: string
    GamerTag: string option
}

type ScreenState =
    | MostrandoMenuPrincipal
    | AgregandoAmigo
    | ListandoAmigos
    | BuscandoAmigo
    | BorrandoAmigo
    | ActualizandoAmigo
    | Terminado


type State = {
    ScreenState: ScreenState
    BaseDeDatos: Amigo list
}



let mainMenuElements = [|
    "Agregar Amigo", AgregandoAmigo
    "Listar Amigos", ListandoAmigos
    "Buscar Amigo", BuscandoAmigo
    "Borrar Amigo", BorrandoAmigo
    "Actualizar Amigo", ActualizandoAmigo
    "Salir", Terminado
|]

let mostrarMenuPrincipal state =
    mostrarMensajeCentrado "Bienvenido Programa de Amigos" 0 ConsoleColor.Green
    mostrarMensajeCentrado "Menu Principal" 5 ConsoleColor.Blue

    let mapa =
        mainMenuElements
        |> Array.fold (fun (i, mapa) (nombre, accion) ->
            mostrarMensaje $"{i + 1}. {nombre}" 5 (10 + i) ConsoleColor.Yellow
            i + 1, mapa |> Map.add $"{i + 1}" accion
        ) (0, Map.empty)
        |> snd

    mostrarMensaje "Elige tu opcion: " 5 (11 + mainMenuElements.Length) ConsoleColor.Yellow
    let op = Console.ReadLine()
    let screen = mapa |> Map.tryFind op |> Option.defaultValue state.ScreenState
    { state with ScreenState = screen }

let agregarAmigo datos =
    mostrarMensajeCentrado "Agrega un Amigo" 0 ConsoleColor.Green
    mostrarMensaje "Nombre: " 5 10 ConsoleColor.Yellow
    let nombre = Console.ReadLine()

    mostrarMensaje "Email: " 5 11 ConsoleColor.Yellow
    let email = Console.ReadLine()

    mostrarMensaje "GamerTag: (presiona Enter si no tiene) " 5 12 ConsoleColor.Yellow
    let gamerTag =
        match Console.ReadLine() with
        | "" -> None
        | x -> Some x

    let nuevoAmigo = {
        Nombre = nombre
        Email = email
        GamerTag = gamerTag
    }

    nuevoAmigo :: datos


let listarAmigos (datos: Amigo list) =
    mostrarMensajeCentrado "Listado De Amigos" 0 ConsoleColor.Green
    let nombre = "Nombre"
    let email = "email"
    let gamerTag = "Gamer Tag"
    mostrarMensaje $"%-10s{nombre} %-20s{email} %-20s{gamerTag}" 5 2 ConsoleColor.Yellow

    datos
    |> Seq.iteri (fun i amigo ->
        let gamerTag = amigo.GamerTag |> Option.defaultValue "No tiene"
        mostrarMensaje $"%-10s{amigo.Nombre} %-20s{amigo.Email} %-20s{gamerTag}" 5 (3 + i) ConsoleColor.Blue
    )

    mostrarMensaje "Pulsa Enter para continuar" 5 (4 + datos.Length) ConsoleColor.Yellow
    Console.ReadLine() |> ignore

let buscarAmigo datos =
    mostrarMensajeCentrado "Buscar Amigo" 0 ConsoleColor.Green
    mostrarMensaje "Entra el nomber del amigo a buscar: " 5 5 ConsoleColor.Yellow
    let nombre = Console.ReadLine()

    datos
    |> Seq.tryFind (fun e -> e.Nombre.ToUpper() = nombre.ToUpper())
    |> fun x ->
        match x with
        | None ->
            mostrarMensaje "No se encontró el amigo" 5 7 ConsoleColor.Yellow
        | Some amigo ->
            let nombre = "Nombre"
            let email = "email"
            let gamerTag = "Gamer Tag"
            mostrarMensaje $"%-10s{nombre} %-20s{email} %-20s{gamerTag}" 5 7 ConsoleColor.Yellow
            let gamerTag = amigo.GamerTag |> Option.defaultValue "No tiene"
            mostrarMensaje $"%-10s{amigo.Nombre} %-20s{amigo.Email} %-20s{gamerTag}" 5 8 ConsoleColor.Blue

    mostrarMensaje "Pulsa Enter para continuar" 5 10 ConsoleColor.Yellow
    Console.ReadLine() |> ignore

let mismoNombre (a: string) (b: string) =
    String.Equals(a, b, StringComparison.OrdinalIgnoreCase)

let pausar y color =
    mostrarMensaje "Pulsa Enter para continuar" 5 y color
    Console.ReadLine() |> ignore

let leerTextoConDefecto etiqueta valorActual y =
    mostrarMensaje $"{etiqueta}: {valorActual} (Enter para conservar): " 5 y ConsoleColor.Blue
    match Console.ReadLine() with
    | "" -> valorActual
    | valor -> valor

let leerGamerTagConDefecto (gamerTagActual: string option) y =
    let textoActual = gamerTagActual |> Option.defaultValue "No tiene"
    mostrarMensaje $"GamerTag: {textoActual} (Enter para conservar, espacio para eliminar): " 5 y ConsoleColor.Blue
    match Console.ReadLine() with
    | "" -> gamerTagActual
    | " " -> None
    | valor -> Some valor

let actualizarAmigo state =
    mostrarMensajeCentrado "Actualizar Amigo" 0 ConsoleColor.Green
    mostrarMensaje "Entra el nombre del amigo a actualizar: " 5 5 ConsoleColor.Yellow
    let nombreBuscado = Console.ReadLine()

    match state.BaseDeDatos |> List.tryFind (fun a -> mismoNombre a.Nombre nombreBuscado) with
    | None ->
        mostrarMensaje "No se encontró el amigo" 5 7 ConsoleColor.Yellow
        pausar 10 ConsoleColor.Yellow
        state
    | Some amigo ->
        let nuevoNombre = leerTextoConDefecto "Nombre" amigo.Nombre 8
        let nuevoEmail = leerTextoConDefecto "Email" amigo.Email 9
        let nuevoGamerTag = leerGamerTagConDefecto amigo.GamerTag 10

        let amigoActualizado = {
            amigo with
                Nombre = nuevoNombre
                Email = nuevoEmail
                GamerTag = nuevoGamerTag
        }

        let nuevaBaseDeDatos =
            state.BaseDeDatos
            |> List.map (fun actual ->
                if mismoNombre actual.Nombre amigo.Nombre then amigoActualizado else actual)

        pausar 12 ConsoleColor.Yellow
        {
            state with
                BaseDeDatos = nuevaBaseDeDatos
                ScreenState = MostrandoMenuPrincipal
        }

        
let borrarAmigo datos =
    mostrarMensajeCentrado "Borrqar Amigo" 0 ConsoleColor.Green
    mostrarMensaje "Entra el nomber del amigo a borrar: " 5 5 ConsoleColor.Yellow
    let nombre = Console.ReadLine()

    let nuevaLista =
        datos
        |> Seq.tryFind (fun e -> e.Nombre.ToLower() = nombre.ToLower())
        |> fun x ->
            match x with
            | None ->
                mostrarMensaje "No se encontró el amigo" 5 7 ConsoleColor.Yellow
                datos
            | Some _ ->
                datos |> Seq.filter (fun e -> e.Nombre.ToUpper() <> nombre.ToUpper()) // Esta linea filtra la base de datos

    mostrarMensaje "Pulsa Enter para continuar" 5 10 ConsoleColor.Yellow
    Console.ReadLine() |> ignore
    nuevaLista // Debemos retornar una nueva base de datos

let initialState = {
    ScreenState = MostrandoMenuPrincipal
    BaseDeDatos = []
}

let rec mainLoop state =
    Console.Clear()
    if state.ScreenState <> Terminado then
        let newState =
            match state.ScreenState with
            | MostrandoMenuPrincipal ->
                mostrarMenuPrincipal state
            | AgregandoAmigo ->
                let nuevosDatos = agregarAmigo state.BaseDeDatos
                { state with ScreenState = MostrandoMenuPrincipal; BaseDeDatos = nuevosDatos }
            | ListandoAmigos ->
                listarAmigos state.BaseDeDatos
                { state with ScreenState = MostrandoMenuPrincipal }
            | BuscandoAmigo ->
                state.BaseDeDatos |> buscarAmigo
                { state with ScreenState = MostrandoMenuPrincipal }
            | ActualizandoAmigo ->
                actualizarAmigo state
            | BorrandoAmigo ->
                let nuevosDatos = state.BaseDeDatos |> borrarAmigo |> Seq.toList
                { state with ScreenState = MostrandoMenuPrincipal; BaseDeDatos = nuevosDatos }
            | Terminado ->
                { state with ScreenState = Terminado }

        mainLoop newState


initialState
|> mainLoop

(*

Tarea modificar actualizar amigo para manejar correctamente el GamerTag
eso incluye imprimer la informacion correcta en pantalla
Y tambien agregar la opcion de eliminar el gamertag.

Refactorizar toda la funcion actualizarAmiga, para que deje ser tan horrible
Y sea elegante y breve.
*)