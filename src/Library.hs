module Library where
import PdePreludat

doble :: Number -> Number
doble numero = numero + numero

{--El reconocido mago de la cicatriz, 
viendo que su trabajo como Auror se tornó francamente aburrido luego de derrotar a Riddle, 
decidió poner un local de comidas especializado en preparaciones dulces--}

{--Modelar los postres. Un mismo postre puede tener muchos sabores, tiene un peso y se sirve a cierta temperatura.
Por ejemplo, un bizcocho borracho de fruta y crema de 100 gramos servido a 25°C.--}

data Postre = UnPostre{
    sabores :: Sabores,
    peso :: Number,
    temperatura :: Number
} deriving(Show, Eq)

type Sabores = [String]
saboresTruthNukeCake :: Sabores
saboresTruthNukeCake = ["Bomba"]
saboresEldenRing :: Sabores
saboresEldenRing = ["Cereza , Menta"]

type Hechizo = Postre -> Postre

postresDisponibles = [truthnukecake, eldenringcake]

truthnukecake = UnPostre {
    sabores = saboresTruthNukeCake,
    peso = 500,
    temperatura = 200
}

eldenringcake = UnPostre{
    sabores = saboresEldenRing,
    peso = 100,
    temperatura = -1
}

{--Modelar los hechizos, sabiendo que deberían poderse agregar más sin modificar el código existente. 
Por ahora existen los siguientes:

Incendio: calienta el postre 1 grado y lo hace perder 5% de su peso.
Immobulus: congela el postre, llevando su temperatura a 0.
Wingardium Leviosa: levanta el postre en el aire y lo deja caer, 
lo que agrega a sus sabores el sabor “concentrado”. Además, pierde 10% de su peso.
Diffindo: Corta el postre, disminuyendo su peso en el porcentaje indicado. 
Riddikulus: Requiere como información adicional un sabor y 
lo agrega a los sabores que tiene un postre, pero invertido.
Avada kedavra: Hace lo mismo que el immobulus pero además hace que el postre pierda todos sus sabores.
--}

porcentajePesoPostre :: Number -> Number -> Number
porcentajePesoPostre peso porcentaje = peso * (porcentaje / 100)

hechizoIncendio :: Hechizo
hechizoIncendio postre = postre { peso = peso postre - porcentajePesoPostre(peso postre) 5,
temperatura = temperatura postre + 1}

hechizoImmobulus :: Hechizo
hechizoImmobulus postre = postre {temperatura = 0}

hechizoWingardiumLeviosa :: Hechizo
hechizoWingardiumLeviosa postre = postre {sabores = sabores postre ++ ["concentrado"],
peso = peso postre - porcentajePesoPostre (peso postre) 10}

hechizoDiffindo :: Number -> Hechizo
hechizoDiffindo porcentaje postre = postre {peso = peso postre - porcentajePesoPostre (peso postre) porcentaje}

hechizoRiddikulus :: String -> Hechizo
hechizoRiddikulus saborNuevo postre = postre {sabores = sabores postre ++ [reverse saborNuevo]}

hechizoAvadaKedavra :: Hechizo
hechizoAvadaKedavra postre = hechizoImmobulus (postre {sabores = []})

{--Dado un conjunto de postres en la mesa, 
saber si hacerles un determinado hechizo los dejará listos 
(un postre está listo cuando pesa algo más que cero, tiene algún sabor y además no está congelado).--}

tieneSabores :: Postre -> Bool
tieneSabores postre = not (null (sabores postre))

noEstaCongelado :: Postre -> Bool
noEstaCongelado postre = temperatura postre > 0

postreEstaListo :: Postre -> Bool
postreEstaListo postre =
    peso postre > 0 && 
    tieneSabores postre &&
    noEstaCongelado postre

postresListos :: Hechizo -> [Postre] -> Bool
postresListos hechizo postres = all postreEstaListo (map hechizo postres)

{--Dado un conjunto de postres en la mesa, conocer el peso promedio de los postres listos.--}

filtrarPostresListos :: [Postre] -> [Postre]
filtrarPostresListos postres = filter postreEstaListo postres

pesoPromedioDePostresListos :: [Postre] -> Number
pesoPromedioDePostresListos postres =
    sum(map peso(filtrarPostresListos postres)) / length(filtrarPostresListos postres)

{--De un mago se conocen sus hechizos aprendidos y la cantidad de horrocruxes que tiene--}

{--Hacer que un mago asista a la clase de defensa contra las cocinas oscuras y 
practique con un hechizo sobre un postre (se espera obtener el mago). 
Cuando un mago practica con un hechizo, lo agrega a sus hechizos aprendidos. 
Además si el resultado de usar el hechizo en el postre es el mismo que aplicarle 
“avada kedavra” al postre, entonces suma un horrocrux.--}

data Mago = UnMago{
    hechizosAprendidos :: [Hechizo],
    horrocruxes :: Number
}

practicar :: Hechizo -> Postre -> Mago -> Mago
practicar hechizo postre mago = 
    mago {
    hechizosAprendidos = hechizosAprendidos mago ++ [hechizo],
    horrocruxes = sumarHorrocrux mago hechizo postre
    }

sumarHorrocrux :: Mago -> Hechizo -> Postre -> Number
sumarHorrocrux mago hechizo postre
        | hechizo postre == hechizoAvadaKedavra postre = horrocruxes mago + 1
        | otherwise = horrocruxes mago

{--Dado un postre y un mago obtener su mejor hechizo, 
que es aquel de sus hechizos que deja al postre con más cantidad de sabores luego de usarlo.--}

cantidadSabores :: Postre -> Number
cantidadSabores postre = length (sabores postre)

esMejorHechizo :: Postre -> Hechizo -> Hechizo -> Bool
esMejorHechizo postre hechizo1 hechizo2 =
    cantidadSabores (hechizo1 postre) > cantidadSabores (hechizo2 postre)

mejorEntreHechizos :: Postre -> Hechizo -> Hechizo -> Hechizo
mejorEntreHechizos postre hechizo1 hechizo2
    | esMejorHechizo postre hechizo1 hechizo2 = hechizo1
    | otherwise = hechizo2

obtenerMejorHechizo :: Postre -> Mago -> Hechizo
obtenerMejorHechizo postre mago = foldl1 (mejorEntreHechizos postre) (hechizosAprendidos mago)

{--Construir una lista infinita de postres, y construir un mago con infinitos hechizos--}

postresInfinitos :: [Postre]
postresInfinitos = repeat truthnukecake

magoInfinito :: Mago
magoInfinito = UnMago {
    hechizosAprendidos = repeat hechizoIncendio,
    horrocruxes = 0
}

{--Suponiendo que hay una mesa con infinitos postres, y pregunto si algún hechizo los deja listos 
¿Existe alguna consulta que pueda hacer para que me sepa dar una respuesta? 
Justificar conceptualmente.--}

{--RTA:
Si, existen consultas que pueden dar respuestas sobre una lista infinita gracias a la lazy evaluation.
Por ejemplo una consulta como any que finaliza si encuentra un elemento que cumpla dicha condicion.
Sin embargo, consultas como all que recorren toda la lista, 
no podran finalizar la lectura de la lista infinita nunca.
--}

{--Suponiendo que un mago tiene infinitos hechizos 
¿Existe algún caso en el que se puede encontrar al mejor hechizo? Justificar conceptualmente.--}

{--RTA:
No es posible encontrar el mejor hechizo si tiene hechizos infinitos,
Ya que para saber cual es el mejor tiene que comparar con todos los otros.
Como la lista es infinita, la busqueda nunca termina y no se lograria obtener un resultado.
--}