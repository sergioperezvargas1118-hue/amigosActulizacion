open System
open System.IO
let ancho = Console.BufferWidth
let mostrarMensaje (mensaje:string) x y color =
    Console.SetCursorPosition(x,y)
    Console.ForegroundColor <- color
    mensaje |> Console.Write
//
// Esta funcion solo saca mensajes centrados
//
let mostrarMensajeCentrado (mensaje:string) y color =
    let x = (ancho-mensaje.Length)/2
    mostrarMensaje mensaje x y color


type TipoDocumento =
    | TI
    | CC
    | CE

let tipoDocumentoAString tipoDocumento =
    match tipoDocumento with
    | TI -> "TI"
    | CC -> "CC"
    | CE -> "CE"

let stringATipoDocumento (texto: string) =
    match texto.ToUpperInvariant() with
    | "TI" -> TI
    | "CC" -> CC
    | "CE" -> CE
    | _ -> invalidArg (nameof texto) "Tipo de documento no válido."

type Persona = {
    Nombre: string
    Apellido: string
    Email: string
    Documento: string
    TipoDocumento: TipoDocumento
    Telefono: string option
    Direccion: string
    Ciudad: string

}

type ScreenState =
| MostrandoMenuPrincipal
| AgregandoPresona
| ListandoPresonas
| BuscandoPresona
| BorrandoPresona
| ActualizandoPresona
| Terminado


type State = {
    ScreenState: ScreenState
    BaseDeDatos: Persona list
}
let convertirACSVRow (persona: Persona) =
    let tipoDoc = tipoDocumentoAString persona.TipoDocumento
    $"{persona.Nombre},{persona.Apellido},{persona.Email},{persona.Documento},{tipoDoc},{persona.Telefono},{persona.Direccion},{persona.Ciudad}"

let convertirACSV (datos: Persona list) =
    datos
    |> List.map convertirACSVRow

let guardarDatos (datos: Persona list) =
    let csv = datos |> convertirACSV
    File.WriteAllLines("datos.csv", csv)

let convertirRowAPersona (row: string) : Persona option =
    let valores = row.Split(",")
    match valores.Length with
    | 8 ->
        Some {
            Nombre = valores[0]
            Apellido = valores[1]
            Email = valores[2]
            Documento = valores[3]
            TipoDocumento = stringATipoDocumento valores[4]
            Telefono = match valores[5] with
                       | "" -> None
                       | tel -> Some tel 
            Direccion = valores[6]
            Ciudad = valores[7]
        }
    | _ -> None

let cargarDatos () : Persona list =
    if File.Exists("datos.csv") then
        File.ReadAllLines("datos.csv")
        |> Array.choose convertirRowAPersona
        |> Array.toList
    else
        []


let mainMenuElements = [|
    "Agregar Persona",AgregandoPresona
    "Listar Personas",ListandoPresonas
    "Buscar Persona", BuscandoPresona
    "Borrar Persona", BorrandoPresona
    "Actualizar Persona", ActualizandoPresona
    "Salir", Terminado
|]

let mostrarMenuPrincipal (state: State) : State =
    Console.Clear()
    Console.ResetColor()

    mostrarMensajeCentrado "Bienvenido Programa de Personas" 0 ConsoleColor.Green
    mostrarMensajeCentrado "Menu Principal" 5 ConsoleColor.Blue

    let mapa =
        mainMenuElements
        |> Array.fold (fun (i, mapa) (nombre, accion) ->
            mostrarMensaje $"{i + 1}. {nombre}" 5 (10 + i) ConsoleColor.Yellow
            i + 1, mapa |> Map.add $"{i + 1}" accion
        ) (0, Map.empty)
        |> snd

    mostrarMensaje "Elige tu opcion: " 5 (11 + mainMenuElements.Length) ConsoleColor.Yellow
    Console.ResetColor()

    let op = Console.ReadLine()
    let screen =
        mapa
        |> Map.tryFind op
        |> Option.defaultValue state.ScreenState

    { state with ScreenState = screen }


let AletraComfrimacion ()=
    mostrarMensaje "¿Desea continuar? (S/N): " 5 15 ConsoleColor.Red
    let respuesta = Console.ReadLine().Trim().ToUpper()
    match respuesta with
    | "S" -> true
    | _ -> false


let agregarPersona (state: State) : State =
    Console.Clear()
    Console.ResetColor()

    mostrarMensajeCentrado "Agrega una Persona" 0 ConsoleColor.Green

    mostrarMensaje "Nombre: " 5 5 ConsoleColor.Yellow
    let nombre = Console.ReadLine()

    mostrarMensaje "Apellido: " 5 6 ConsoleColor.Yellow
    let apellido = Console.ReadLine()

    mostrarMensaje "Email: " 5 7 ConsoleColor.Yellow
    let email = Console.ReadLine()

    mostrarMensaje "Tipo de Documento (TI / CC / CE): " 5 8 ConsoleColor.Yellow
    let tipoDocumento =
        Console.ReadLine().Trim().ToUpper()
        |> stringATipoDocumento

    mostrarMensaje "Documento: " 5 9 ConsoleColor.Yellow
    let documento = Console.ReadLine()

    mostrarMensaje "Telefono entre sis no tienees: " 5 10 ConsoleColor.Yellow
    let telefono = Console.ReadLine()

    mostrarMensaje "Direccion: " 5 11 ConsoleColor.Yellow
    let direccion = Console.ReadLine()

    mostrarMensaje "Ciudad: " 5 12 ConsoleColor.Yellow
    let ciudad = Console.ReadLine()
    if not (AletraComfrimacion()) then
        mostrarMensaje "Operacion cancelada. Presiona Enter para volver..." 5 15 ConsoleColor.Red
        Console.ReadLine() |> ignore
        { state with ScreenState = MostrandoMenuPrincipal }
    else
        let nuevaPersona = {
            Nombre = nombre
            Apellido = apellido
            Email = email
            Documento = documento
            TipoDocumento = tipoDocumento
            Telefono =
                if String.IsNullOrWhiteSpace telefono then None
                else Some telefono
            Direccion = direccion
            Ciudad = ciudad
        }

        let nuevaBase = nuevaPersona :: state.BaseDeDatos
        nuevaBase |> guardarDatos

        mostrarMensaje "Persona guardada exitosamente. Presiona Enter para volver..." 5 15 ConsoleColor.Green
        Console.ReadLine() |> ignore

        { state with BaseDeDatos = nuevaBase; ScreenState = MostrandoMenuPrincipal }


let encontrarPersona (documento: string) (datos: Persona list) =
    datos
    |> List.tryFind (fun p -> p.Documento.Trim().ToUpper() = documento.Trim().ToUpper())

let removerPersona (documento: string) (datos: Persona list) =
    datos
    |> List.filter (fun p -> p.Documento.Trim().ToUpper() <> documento.Trim().ToUpper())

let actualizarString (mensaje: string) (viejo: string) x y color =
    mostrarMensaje $"{mensaje}: {viejo} (Enter para conservar): " x y color
    match Console.ReadLine() with
    | "" -> viejo
    | nuevo -> nuevo

let actualizarStringOption (mensaje: string) (viejo: string option) x y color =
    let textoActual = viejo |> Option.defaultValue "No Tiene"
    mostrarMensaje $"{mensaje}: {textoActual} (Enter para conservar, * para borrar): " x y color
    match Console.ReadLine() with
    | "*" -> None
    | "" -> viejo
    | nuevo -> Some nuevo


let actualizarPersona (state: State) : State =
    Console.Clear()
    Console.ResetColor()

    mostrarMensajeCentrado "Actualizar Persona" 0 ConsoleColor.Green
    mostrarMensaje "Entra el documento de la persona a actualizar: " 5 5 ConsoleColor.Yellow
    let documento = Console.ReadLine()

    state.BaseDeDatos
    |> encontrarPersona documento
    |> function
        | None ->
            mostrarMensaje "No se encontro la persona" 5 7 ConsoleColor.Red
            mostrarMensaje "Pulsa Enter para continuar" 5 10 ConsoleColor.Yellow
            Console.ReadLine() |> ignore
            { state with ScreenState = MostrandoMenuPrincipal }

        | Some persona ->
            let nuevoNombre = actualizarString "Nombre" persona.Nombre 5 8 ConsoleColor.Blue
            let nuevoApellido = actualizarString "Apellido" persona.Apellido 5 9 ConsoleColor.Blue
            let nuevoEmail = actualizarString "Email" persona.Email 5 10 ConsoleColor.Blue

            let tipoActual = tipoDocumentoAString persona.TipoDocumento
            let nuevoTipoStr = actualizarString "Tipo Documento (TI/CC/CE)" tipoActual 5 11 ConsoleColor.Blue
            let nuevoTipo = nuevoTipoStr.Trim().ToUpper() |> stringATipoDocumento

            let nuevoDocumento = actualizarString "Documento" persona.Documento 5 12 ConsoleColor.Blue
            let nuevoTelefono = actualizarStringOption "Telefono" persona.Telefono 5 13 ConsoleColor.Blue
            let nuevaDireccion = actualizarString "Direccion" persona.Direccion 5 14 ConsoleColor.Blue
            let nuevaCiudad = actualizarString "Ciudad" persona.Ciudad 5 15 ConsoleColor.Blue
            if not (AletraComfrimacion()) then
                mostrarMensaje "Operacion cancelada. Presiona Enter para volver..." 5 17 ConsoleColor.Red
                Console.ReadLine() |> ignore
                { state with ScreenState = MostrandoMenuPrincipal }
            else
                let personaActualizada = {
                    Nombre = nuevoNombre
                    Apellido = nuevoApellido
                    Email = nuevoEmail
                    Documento = nuevoDocumento
                    TipoDocumento = nuevoTipo
                    Telefono = nuevoTelefono
                    Direccion = nuevaDireccion
                    Ciudad = nuevaCiudad
                }

                let baseSinVieja = state.BaseDeDatos |> removerPersona persona.Documento
                let nuevosDatos = personaActualizada :: baseSinVieja
                nuevosDatos |> guardarDatos

                mostrarMensaje "Persona actualizada. Pulsa Enter para continuar" 5 17 ConsoleColor.Green
                Console.ReadLine() |> ignore

                { state with BaseDeDatos = nuevosDatos; ScreenState = MostrandoMenuPrincipal }

let borrarPersona (state: State) : State =
    Console.Clear()
    Console.ResetColor()

    mostrarMensajeCentrado "Borrar Persona" 0 ConsoleColor.Green
    mostrarMensaje "Entra el documento de la persona a borrar: " 5 5 ConsoleColor.Yellow
    let documento = Console.ReadLine()
    if not (AletraComfrimacion()) then
        mostrarMensaje "Operacion cancelada. Presiona Enter para volver..." 5 15 ConsoleColor.Red
        Console.ReadLine() |> ignore
        { state with ScreenState = MostrandoMenuPrincipal }
    else
        let nuevaLista =
            state.BaseDeDatos
            |> encontrarPersona documento
            |> function
                | None ->
                    mostrarMensaje "No se encontro la persona" 5 7 ConsoleColor.Red
                    state.BaseDeDatos
                | Some p ->
                    mostrarMensaje $"Persona {p.Nombre} {p.Apellido} borrada." 5 7 ConsoleColor.Green
                    state.BaseDeDatos |> removerPersona documento

        mostrarMensaje "Pulsa Enter para continuar" 5 10 ConsoleColor.Yellow
        Console.ReadLine() |> ignore

        nuevaLista |> guardarDatos
        { state with BaseDeDatos = nuevaLista; ScreenState = MostrandoMenuPrincipal } 

    
let listarPersonas (state: State) : State =
    Console.Clear()
    Console.ResetColor()

    mostrarMensajeCentrado "Listado De Personas" 0 ConsoleColor.Green

    let tipo = "Tipo"
    let doc = "Documento"
    let nombre = "Nombre"
    let apellido = "Apellido"
    let email = "Email"
    let tel = "Telefono"
    let dir = "Direccion"
    let ciudad = "Ciudad"

    mostrarMensaje $"%-5s{tipo} %-12s{doc} %-13s{nombre} %-13s{apellido} %-22s{email} %-12s{tel} %-18s{dir} %-12s{ciudad}" 2 2 ConsoleColor.Yellow

    state.BaseDeDatos
    |> Seq.iteri (fun i persona ->
        let tipoStr = tipoDocumentoAString persona.TipoDocumento
        let telStr = persona.Telefono |> Option.defaultValue "No tiene"
        mostrarMensaje $"%-5s{tipoStr} %-12s{persona.Documento} %-13s{persona.Nombre} %-13s{persona.Apellido} %-22s{persona.Email} %-12s{telStr} %-18s{persona.Direccion} %-12s{persona.Ciudad}" 2 (3 + i) ConsoleColor.Blue
    )

    mostrarMensaje "Pulsa Enter para continuar" 2 (4 + state.BaseDeDatos.Length) ConsoleColor.Yellow
    Console.ReadLine() |> ignore

    { state with ScreenState = MostrandoMenuPrincipal }


type BuscarPersonaState =
    | BuscarDocumento
    | BuscarNombre
    | BuscarApellido
    | BuscarCiudad
    | VolverMenuPrincipal

let buscarMenuElements = [|
    "Buscar por Documento", BuscarDocumento
    "Buscar por Nombre", BuscarNombre
    "Buscar por Apellido", BuscarApellido
    "Buscar por Ciudad", BuscarCiudad
    "Volver al Menu Principal", VolverMenuPrincipal
|]

// Función auxiliar para imprimir una lista de resultados (0, 1 o varias personas)
let mostrarResultadosBusqueda (resultados: Persona list) (yInicio: int) =
    match resultados with
    | [] ->
        mostrarMensaje "No se encontraron personas con ese criterio." 5 yInicio ConsoleColor.Red
        mostrarMensaje "Pulsa Enter para continuar" 5 (yInicio + 3) ConsoleColor.Yellow
    | lista ->
        let tipo = "Tipo"
        let doc = "Documento"
        let nombre = "Nombre"
        let apellido = "Apellido"
        let email = "Email"
        let tel = "Telefono"
        let dir = "Direccion"
        let ciudad = "Ciudad"

        mostrarMensaje $"%-5s{tipo} %-12s{doc} %-13s{nombre} %-13s{apellido} %-22s{email} %-12s{tel} %-18s{dir} %-12s{ciudad}" 2 yInicio ConsoleColor.Yellow

        lista
        |> List.iteri (fun i persona ->
            let tipoStr = tipoDocumentoAString persona.TipoDocumento
            let telStr = persona.Telefono |> Option.defaultValue "No tiene"
            mostrarMensaje $"%-5s{tipoStr} %-12s{persona.Documento} %-13s{persona.Nombre} %-13s{persona.Apellido} %-22s{persona.Email} %-12s{telStr} %-18s{persona.Direccion} %-12s{persona.Ciudad}" 2 (yInicio + 1 + i) ConsoleColor.Blue
        )

        mostrarMensaje "Pulsa Enter para continuar" 2 (yInicio + 2 + lista.Length) ConsoleColor.Yellow

    Console.ReadLine() |> ignore

// Sub-bucle para manejar el menú de búsqueda
let rec buscarPersonaLoop (datos: Persona list) =
    Console.Clear()
    Console.ResetColor()

    mostrarMensajeCentrado "Buscar Persona" 0 ConsoleColor.Green
    mostrarMensajeCentrado "Seleccione el criterio de busqueda" 3 ConsoleColor.Blue

    let mapa =
        buscarMenuElements
        |> Array.fold (fun (i, mapa) (nombre, accion) ->
            mostrarMensaje $"{i + 1}. {nombre}" 5 (6 + i) ConsoleColor.Yellow
            i + 1, mapa |> Map.add $"{i + 1}" accion
        ) (0, Map.empty)
        |> snd

    mostrarMensaje "Elige tu opcion: " 5 (7 + buscarMenuElements.Length) ConsoleColor.Yellow
    Console.ResetColor()

    let op = Console.ReadLine()
    match mapa |> Map.tryFind op with
    | None ->
        // Si escribe una opción inválida, vuelve a mostrar el submenú de búsqueda
        buscarPersonaLoop datos

    | Some VolverMenuPrincipal ->
        () // Sale del sub-bucle y regresa al menú principal

    | Some criterio ->
        Console.Clear()
        Console.ResetColor()

        let resultados =
            match criterio with
            | BuscarDocumento ->
                mostrarMensajeCentrado "Buscar por Documento" 0 ConsoleColor.Green
                mostrarMensaje "Entra el documento a buscar: " 5 4 ConsoleColor.Yellow
                let doc = Console.ReadLine().Trim().ToUpper()
                datos |> List.filter (fun p -> p.Documento.Trim().ToUpper() = doc)

            | BuscarNombre ->
                mostrarMensajeCentrado "Buscar por Nombre" 0 ConsoleColor.Green
                mostrarMensaje "Entra el nombre a buscar: " 5 4 ConsoleColor.Yellow
                let nom = Console.ReadLine().Trim().ToUpper()
                datos |> List.filter (fun p -> p.Nombre.Trim().ToUpper() = nom)

            | BuscarApellido ->
                mostrarMensajeCentrado "Buscar por Apellido" 0 ConsoleColor.Green
                mostrarMensaje "Entra el apellido a buscar: " 5 4 ConsoleColor.Yellow
                let ape = Console.ReadLine().Trim().ToUpper()
                datos |> List.filter (fun p -> p.Apellido.Trim().ToUpper() = ape)

            | BuscarCiudad ->
                mostrarMensajeCentrado "Buscar por Ciudad" 0 ConsoleColor.Green
                mostrarMensaje "Entra la ciudad a buscar: " 5 4 ConsoleColor.Yellow
                let ciu = Console.ReadLine().Trim().ToUpper()
                datos |> List.filter (fun p -> p.Ciudad.Trim().ToUpper() = ciu)

            | VolverMenuPrincipal -> []

        mostrarResultadosBusqueda resultados 7
        buscarPersonaLoop datos 


let buscarPersona (state: State) : State =
    buscarPersonaLoop state.BaseDeDatos
    { state with ScreenState = MostrandoMenuPrincipal }

let initialState = {
    ScreenState = MostrandoMenuPrincipal
    BaseDeDatos = cargarDatos ()
}

let rec mainLoop (state: State) =
    Console.Clear()
    if state.ScreenState <> Terminado then
        let newState =
            match state.ScreenState with
            | MostrandoMenuPrincipal ->
                mostrarMenuPrincipal state
            | AgregandoPresona ->
                agregarPersona state
            | ListandoPresonas ->
                listarPersonas state
            | BuscandoPresona ->
                 buscarPersona state
            | ActualizandoPresona ->
                actualizarPersona state
            | BorrandoPresona ->
                borrarPersona state
            | Terminado ->
                state
        mainLoop newState


initialState 
|> mainLoop 
