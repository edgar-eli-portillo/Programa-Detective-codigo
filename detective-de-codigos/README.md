# Detective de Códigos

Conversor de codificaciones y juego de descifrado en Haskell. El núcleo es puro: las funciones reciben valores y producen valores nuevos; solo la interfaz utiliza IO y una referencia local para conservar el estado de cada ventana.

## Requisitos y ejecución

Se necesitan GHC 9.x, Cabal, conexión a Internet para instalar dependencias y un navegador. Desde el directorio del proyecto:

```sh
cabal update
cabal build all
cabal test
cabal run detective-de-codigos
```

Threepenny sirve la interfaz localmente. Después de arrancar, abre `http://127.0.0.1:8023` en el navegador; déjalo abierto mientras juegas. El servidor permanece activo hasta que pulses Ctrl+C en la terminal. El primer `build` puede tardar porque instala sus dependencias transitivas. HUnit solo se usa para las pruebas.

## Cómo jugar

Pulsa **Nuevo reto**, descifra el mensaje, introduce el original y pulsa **Enviar**. **Pista** muestra una pista general; un fallo muestra una pista adaptada a la respuesta. El panel superior muestra nivel, puntos, racha e historial. Tras acertar, genera otro reto; un reto resuelto se retira para impedir que se puntúe varias veces.

Un acierto suma 10, 25 o 50 puntos según la dificultad, multiplicados por `1 + racha div 3`. La racha utilizada incluye el acierto actual: el tercer acierto consecutivo duplica la puntuación base. Un fallo reinicia la racha y no resta puntos. El nivel aumenta mientras los puntos alcancen `nivel * 100`. Las dificultades se asignan por nivel: 1–2 Fácil, 3–4 Medio y 5 en adelante Difícil. La validación ignora mayúsculas y espacios en blanco.

**Cambiar al conversor libre** permite elegir origen y destino. Para codificar desde texto ordinario, usa **Texto plano** como origen; para decodificar, úsalo como destino. En una conversión entre dos técnicas, primero se decodifica el origen y luego se codifica el resultado en el destino. Si el resultado intermedio no pertenece al dominio del destino, se muestra un error. El campo de desplazamiento se utiliza cuando interviene César.

## Dominios y formato

- Romano convierte números decimales enteros de 1 a 3999; al decodificar exige numerales romanos canónicos.
- Morse admite letras A–Z y dígitos 0–9. Sus letras se normalizan a mayúsculas; los códigos se separan por espacios y cada espacio del mensaje se representa con `/`.
- ASCII admite caracteres imprimibles 32–126; los códigos decimales se separan por espacios.
- Base20 convierte enteros decimales no negativos con los dígitos `0`–`9` y `A`–`J` (es una representación textual de base 20, no glifos mayas). Al decodificar, acepta también letras minúsculas.
- César desplaza letras ASCII, conserva mayúsculas, minúsculas y los demás caracteres; admite desplazamientos positivos o negativos.

Las inversiones se garantizan para entradas de esos dominios y representaciones normalizadas: por ejemplo, Morse devuelve mayúsculas y los números se muestran en decimal canónico.

## Diseño de la generación

`generarReto` recibe y devuelve explícitamente `StdGen`; usando distintas semillas se obtienen secuencias reproducibles. Como la firma obligatoria `transicion :: Evento -> EstadoJuego -> (EstadoJuego, String)` no recibe un generador y `EstadoJuego` no tiene un campo para él, **Nuevo reto** deriva una semilla de los datos del estado y del reto anterior. Es una selección determinista, no aleatoriedad externa: estados idénticos producen el mismo reto. Esta decisión conserva los tipos obligatorios y la pureza del núcleo.

Los módulos están en `src/`, la entrada en `app/Main.hs` y las pruebas HUnit en `test/Spec.hs`.
