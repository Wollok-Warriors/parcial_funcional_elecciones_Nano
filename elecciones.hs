import System.FilePath (isValid)

--Defino los paises
type Caracteristica = (String, Float)

data Pais=
    Pais {denominacion::String, habitantes::Int, caracteristicas::[Caracteristica]} deriving Show

--Argentina
argentina :: Pais
argentina=Pais {
    denominacion = "Argentina",
    habitantes = 40000000,
    caracteristicas=[
        ("pobreza",30),
        ("inflacion", 31),    --datos sacados de google
        ("desocupacion", 7.1),
        ("deuda",7200000010),
        ("iva",18),
        ("educacion",91)
    ]
}

--Funcion general para conseguir una caracteristica del pais, en caso de haber mas de una por error, devuelva la primera que encuntre
caracteristicaPais :: Pais -> String ->Caracteristica
caracteristicaPais pais caracteristica = head (filter(esCaracteristica caracteristica) (caracteristicas pais))
    where 
        esCaracteristica carasteristica (x,_)= carasteristica==x
        
--1
crecimientoVegetativo :: Pais -> Int -> Pais
crecimientoVegetativo pais periodos = pais {habitantes=habitantesActualizado}
    where 
        habitantesActualizado = round (fromIntegral (habitantes pais) * (1.05 ^ periodos))
--2
comoEstamos :: Pais -> Bool
comoEstamos pais = deudaPorHabitante>iva 
    where
        deudaPorHabitante = snd (caracteristicaPais pais "deuda") /fromIntegral (habitantes pais)
        iva = snd (caracteristicaPais pais "iva")

comoEstamosDosPeriodos :: Pais -> Bool
comoEstamosDosPeriodos = comoEstamos. (flip crecimientoVegetativo 2)

--3
--                 Las fuerzas politicas van a ser representadas con funciones
gobierno :: (Pais->Pais)->Pais->Pais
gobierno fuerzaPolitica  = (flip crecimientoVegetativo 1).fuerzaPolitica 

--Definición de fuerzas políticas
danielismo :: Pais -> Pais
danielismo pais = pais{caracteristicas= map actualizado (caracteristicas pais)}
    where 
        actualizado("desocupacion",x) = ("desocupacion", max (x-1) 0)
        actualizado("educacion",x) = ("educacion", min(x+10)100)
        actualizado(otracosa,otrovalor)=(otracosa,otrovalor)

margatismo :: Pais->Pais
margatismo pais = pais{caracteristicas= map actualizado (caracteristicas pais)}
    where 
        actualizado("iva",x) = ("iva", 18)
        actualizado("educacion",x) = ("educacion", min(x*1.4)100)
        actualizado(otracosa,otrovalor)=(otracosa,otrovalor)

mauricismo :: Pais->Pais
mauricismo pais = pais{caracteristicas= map actualizado (caracteristicas pais)}
    where 
        actualizado('d':cualquiercosa,x) = ('d':cualquiercosa, x*2)
        actualizado(otracosa,otrovalor)=(otracosa,otrovalor)

--esRelegida :: (Pais->Pais)->Pais->Bool
esRelegida :: (Pais -> Pais) -> Pais -> Bool
esRelegida fuerzaPolitica pais = comoEstamos paisTrasPeriodo
    where
        paisTrasPeriodo= gobierno fuerzaPolitica pais