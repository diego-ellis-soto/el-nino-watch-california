## Qué muestra

Este panel coloca los registros de iNaturalist de la costa de California junto a datos del océano: temperatura diaria, olas de calor marinas, clorofila, surgencia y muestras de agua. Señala animales hallados muertos con más frecuencia de lo habitual, especies que aparecen donde rara vez o nunca se habían registrado y vida marina que la gente ve con más o menos frecuencia que antes. Cubre las mismas regiones y especies marinas que el proyecto [El Niño Watch California](https://www.inaturalist.org/projects/el-nino-watch-california-2026-2027), desde el 1 de octubre de 2026. Se excluyen las especies de agua dulce y de tierra que el proyecto también acepta, como las carpas y los cangrejos de río. Los colimbos, los zambullidores y las tortugas laúd no están en el proyecto, pero aquí sí se cuentan.

Una señal aquí es un motivo para investigar, no una prueba de que El Niño sea la causa.

## Regiones y zonas locales

El proyecto de iNaturalist tiene tres regiones grandes: Norte, Centro y Sur. Aquí también se dividen en diez zonas locales, como la bahía de Monterey. Cada registro pertenece a una sola zona local, y su tasa usa a las personas que registraron vida marina en esa misma zona. Los límites son líneas rectas cerca de cabos y límites de condado, así que un registro junto a un límite puede contar para la zona vecina. Las salidas en barco frente a San Francisco cuentan para Sonoma y Marin.

Si una especie es nueva o rara siempre se decide frente a la región grande, porque la mayoría de las zonas locales tienen muy pocos registros previos.

## Cómo se cuentan los animales muertos

- **Fuente.** Registros de iNaturalist marcados como "Muerto" por observadores o identificadores. Es la consulta que usa [Wildlife Mortality Watch](https://huggingface.co/spaces/diegoellissoto/wildlife-mortality-watch).
- **Un reporte = una persona, una especie, un día, un lugar.** Quien fotografía 80 aves en una caminata suma un reporte, no 80. Así, un observador muy activo no activa por sí solo la alarma de una especie en toda la costa. Todos los animales muertos siguen contando en los totales y en las concentraciones que se explican abajo.
- **Comparado con el esfuerzo.** Cada año hay más gente observando. Los reportes se dividen entre el número de personas que registraron cualquier vida marina en el mismo lugar esa semana. Ese número creció un 71% entre el otoño de 2022 y el de 2026. Por cada 1,000 observadores semanales hubo 80, 91, 87 y 80 reportes en los cuatro otoños anteriores, así que no había tendencia. Este otoño hay 108. Dividir entre salidas, o entre todos los avistamientos de especies vivas, señala las mismas 14 especies (comprobado el 25 de diciembre de 2026).
- **Personas, no fotos.** Este año los buzos están subiendo muchas fotos de peces vivos. Dividir entre fotos haría que los peces y moluscos muertos parecieran más raros de lo que son.
- **Comparado con la temporada.** "Esperado" es la tasa en las mismas fechas de los cuatro años anteriores. Uno de ellos, 2023, también fue de El Niño.

Una especie se señala como inusual solo si se cumple todo esto:

1. al menos 5 reportes de al menos 3 personas;
2. al menos 1.5 veces la tasa esperada, con un intervalo del 95% por encima de 1;
3. una tasa mayor que en cada uno de los cuatro años anteriores.

## ¿Más muertes o solo más animales?

Si hay más colimbos en la costa, también hay más colimbos muertos. Por eso una gráfica de "Mortalidad" divide los muertos entre los vivos que la gente vio, para cada tipo de animal. Un número por encima de lo normal significa que las muertes subieron más que los avistamientos.

- **Muertos y presumiblemente vivos se cuentan de la misma manera:** uno por persona, especie y zona local. El denominador son los avistamientos que no constan como marcados como muertos. Cada periodo anterior se ajusta dentro de las zonas locales al número actual de esos avistamientos. Esto puede compensar en parte el esfuerzo de observación compartido, pero no controla las diferencias en la detección o en los reportes y no es una tasa de mortalidad, una estimación de supervivencia ni una medida de abundancia.
- **La regla** es la de los tipos de vida marina, que se explica más abajo. Un tipo también necesita al menos 10 avistamientos de animales vivos, tanto ahora como en los años anteriores.
- **Con y sin los miembros del proyecto.** Los miembros del proyecto de iNaturalist buscan animales muertos a propósito. Por eso un tipo destaca solo si lo hace con ellos y sin ellos. Del 1 de octubre al 24 de diciembre de 2026, los colimbos estaban en 2.1 veces lo normal y los cormoranes en 1.6 veces, pero sin los miembros esto era demasiado incierto.
- **Cuántos son normales.** En el mismo periodo, seis tipos tuvieron más muertos por cada vivo en toda la costa: quitones, estrellas de mar, zambullidores y achichiliques, pelícanos, araos y alcuelas, y focas y lobos marinos. Los dos últimos están cerca del límite, así que pueden dejar de destacar o volver a hacerlo cuando llegan registros nuevos. En los cuatro otoños anteriores, la misma regla señala de 0 a 5.
- **Menos muertos por cada vivo no significa que murieran menos.** Este otoño la gente vio muchos más peces vivos, y los peces muertos suelen hundirse o ser comidos.
- **Lo que no se puede descartar.** Los animales muertos pueden llegar a la deriva desde otro lugar. Las noticias sobre ellos pueden hacer que la gente registre más. Y algunos animales muertos nunca se marcan como tales, así que cuentan como vivos. Eso hace que la diferencia parezca menor de lo que es.

## Concentraciones de animales muertos

Una concentración es un tramo de costa con muchos más animales muertos de lo normal. Se traza un círculo de 2, 5, 10 o 20 km alrededor de cada punto con un animal muerto. Los registros dentro del círculo se comparan con las mismas fechas de los cuatro años anteriores, tomando en cuenta cuántas personas registran en esa zona local. Es un barrido espacial ([Kulldorff 1997](https://doi.org/10.1080/03610929708831995)) cuyo número esperado viene de los años anteriores ([Neill 2009](https://doi.org/10.1016/j.ijforecast.2008.12.002)).

- **Cada registro cuenta como un animal,** aunque una sola persona los haya encontrado todos.
- **La regla.** Al menos 6 animales muertos, al menos 2.5 veces el número esperado, más que en cada uno de los cuatro años anteriores y un puntaje de barrido de 10 o más. Se conservan los círculos más fuertes y ningún registro se usa dos veces.
- **Aves, mamíferos, peces y tortugas se buscan como grupos.** Las conchas y otros invertebrados se buscan especie por especie, porque quien recoge conchas registra muchas especies en una visita.
- **Probada en años anteriores.** La misma regla encuentra de dos a cinco concentraciones en cada otoño de 2022 a 2025. Este otoño encuentra unas 30.
- **Dos advertencias.** "Sobre todo una persona" significa que la concentración no destacaría sin su observador más activo. "Quizá los mismos animales" significa que al menos la mitad de los registros podrían repetir los de otra persona. En el otoño de 2024, 13 personas registraron un pez guitarra muerto cerca de Carpinteria, y las fotos que revisamos muestran solo uno o dos peces.
- **La causa no es que haya más gente.** Dentro de estos círculos registró vida marina cerca de 1.5 veces más gente que antes. El 24 de diciembre de 2026 comparamos las concentraciones con ese número, en lugar del número de toda la zona local. Las 29 que se pudieron revisar siguieron al menos 2.5 veces por encima de lo normal.
- **No se incluyen los registros con ubicación difuminada,** porque no se conoce su lugar real.
- **Una concentración puede cruzar el límite entre dos zonas.** Aparece en la zona con la mayor parte de sus animales, y siempre con todos sus registros.

## Posibles duplicados

Un registro se marca como posible duplicado cuando la misma persona registró la misma especie a menos de 25 m y 5 minutos, o cuando otra persona la registró a menos de 100 m en los tres días anteriores. **La marca nunca elimina un registro,** porque los animales que mueren juntos también quedan juntos. Comparamos las fotos de 71 de estos pares de una misma persona. Dos mostraban claramente el mismo animal, algunos no estaban claros y el resto eran animales distintos, uno cerca del otro. Entre personas distintas depende del animal: los lobos marinos y los peces a menudo eran el mismo, las aves y las conchas casi nunca.

## Notas que hablan de muchos animales muertos

Algunas personas suben un solo registro y escriben que vieron docenas. Un programa lee el número de la nota, en inglés o español: "al menos 50 aves muertas" da 50, y "docenas" da 24. La lista muestra las notas que mencionan 10 o más, o que dicen que había muchos. El programa puede leer mal una nota, así que abra el registro para comprobarlo. Las fotos también pueden mostrar muchos animales a la vez, como montones de quitones gigantes (*Cryptochiton stelleri*). Esos no se cuentan, así que los totales son mínimos.

## Cómo se cuentan los animales vivos

Las gráficas de "Cambios de distribución" y "Más y menos comunes" comparan cuántas personas vieron animales vivos y algas marinas con las mismas fechas de los cuatro años anteriores. Los registros marcados como muertos no se incluyen.

- **Un conteo = una persona, una especie, un sitio,** sin importar cuántas fotos suba o cuántos días vaya. Los sitios son las diez zonas locales. Las fotos engañarían: en la bahía de Monterey, diez personas hicieron un tercio de los registros, y contar fotos dio otra respuesta para 3 de cada 10 especies.
- **Cada año se registra más, de dos maneras.** Participa más gente y cada persona registra más. Al norte de Point Conception, cada persona anotó 6.3 especies de vida marina este otoño, frente a 4.7 en el otoño de 2022. Dividir solo entre personas haría parecer que la vida marina sube allí entre un 8 y un 10% al año.
- **Por eso cada especie se compara con todos los avistamientos del mismo tipo de vida** en el mismo sitio: las aves con las aves, y los peces, invertebrados y algas entre sí. Así, los cuatro años anteriores quedan cerca de lo normal. Cuando algunas especies suben mucho, las demás parecen un poco menos comunes. Por esa razón, las recién llegadas no entran en el total. Menos de 10 personas las vieron en los años anteriores, pero este otoño fueron el 13% de la vida marina anotada en el sur.
- **Los mamíferos y las tortugas se comparan con el número de personas** que registraron cualquier vida marina, porque cualquiera fotografía una ballena. Por persona, los mamíferos no subieron en los años anteriores.
- **Sitio por sitio.** El número esperado se calcula en cada zona local y luego se suma. Que haya más observadores en San Diego no hace que las especies del sur parezcan más comunes.
- **Esto muestra con qué frecuencia la gente ve una especie, no cuántos animales hay.** La noticia de un visitante raro, o esta misma campaña, hace que la gente busque especies del sur. El agua agitada o turbia aleja a los buzos.
- **Por especie, las últimas semanas parecen un poco más pobres de lo que fueron.** Ahí solo se pueden contar los registros con nombre de especie, y los más recientes todavía esperan el suyo. El 24 de diciembre de 2026, el 80% de los moluscos registrados en el sur del 1 al 20 de diciembre tenía nombre de especie. Para las mismas fechas de 2023 a 2025 es del 88 al 89%.

## Cómo se encuentran los cambios de distribución

Las especies del sur empezaron a llegar en julio de 2026. Por eso cada especie vista desde el 1 de julio se compara con todos los registros de iNaturalist de la misma región anteriores a esa fecha. Aparece en la lista si tenía cinco o menos, o si al menos tres personas la han registrado más veces esta temporada que en todos los años anteriores juntos. **Conocidas de más al sur** significa que el centro de su distribución habitual queda al sur de la región donde se vio. **La más al norte en iNaturalist** significa que ningún registro previo de esa especie en iNaturalist está más al norte en la costa oeste de Norteamérica. El conteo de museos y muestreos viene de GBIF, sin los registros de iNaturalist. No se cuentan los muestreos que buscaron la especie y no la encontraron.

**La distribución habitual** de una especie viene de todos sus registros hasta 2025 en OBIS y GBIF, en el Pacífico oriental, de 10° S a 62° N. Los registros de 2026 quedan fuera, porque El Niño mismo mueve a los animales. Contamos los cuadros de medio grado donde se registró la especie, no los registros, para que los lugares con muchos muestreos no dominen. El centro es la latitud intermedia de esos cuadros, y la barra gris contiene su mitad central. Esto sigue los informes de primeros avistamientos de la bahía de Monterey y San Diego. En 46 especies que muestran esos informes, la mitad de nuestros centros están a menos de 0.55° (61 km) de los suyos, y 9 de cada 10 a menos de 2°. Una especie con menos de 10 cuadros no tiene aquí distribución habitual. En ese caso, "conocida de más al sur" significa que la mayoría de sus registros previos en California, y al menos seis, vienen de regiones más al sur, o que tenía más registros en el Pacífico mexicano que en toda California. Los informes llaman del sur a una especie solo cuando tres cuartas partes de su distribución quedan al sur de la ecorregión marina. Aquí usamos el centro. De otro modo, los peces del golfo de California, que llega hasta 31° N, no contarían como especies del sur en San Diego.

**Más al norte de lo conocido** muestra una especie cuando se cumple al menos una de dos comprobaciones. O bien ningún registro anterior de iNaturalist está más al norte, o bien se vio al menos 100 km más allá de su mapa de la UICN. La primera sirve para todas las especies. La segunda es un extra, porque la Lista Roja de la UICN tiene mapas de distribución de la mayoría de los peces, tiburones, tortugas y mamíferos marinos, pero de muy pocas babosas, cangrejos, medusas o algas. Donde no hay mapa, la ficha dice "Sin mapa de la UICN para esta costa", y nada más cambia.

**El mapa de la UICN** no depende de nuestros registros. Comparamos cada avistamiento con el borde norte del mapa en la costa abierta. Los mapas son aproximados y a menudo terminan en una frontera, así que solo cuenta un avistamiento al menos 100 km al norte del borde. En el golfo de California muchos mapas llegan a 31.8° N, pero un pez de allí tiene que rodear la punta de la península para llegar aquí. Por eso el golfo no cuenta para el borde. Las aves también quedan fuera, porque sus mapas incluyen lugares que solo cruzan en su migración. Un avistamiento fuera del mapa puede ser un cambio real, un animal extraviado o un hueco en el mapa. El centro del mapa de la UICN da la misma respuesta que nuestra distribución habitual a "conocida de más al sur" en 145 de 153 casos. Guardamos solo la latitud del borde, porque la UICN no permite redistribuir sus mapas.

**"1,470 km al norte"** es la distancia desde el centro de la distribución hasta el avistamiento más al norte en el lugar y periodo elegidos, redondeada a 10 km. Indica qué tan inusual es el lugar, no cuánto nadó un animal.

**Un solo lugar** significa que todos los registros confirmados de la especie en esa región desde el 1 de julio están a menos de 10 km entre sí. Si no, dice **Varios lugares**. Un solo lugar puede ser un animal extraviado (divagante), unos pocos animales en un mismo punto o el primero de muchos. Los registros no permiten saber cuál. Las palabras **posible divagante** se añaden solo a animales nuevos o raros en la región que además se conocen de más al sur, o que nunca se habían registrado tan al norte. Un ave o una ballena puede visitar varios lugares, así que varios lugares no prueban que haya varios animales. La etiqueta cambia sola cuando otras personas encuentran la especie en otro sitio. Nunca quita un registro ni cambia un conteo. Para ver los posibles divagantes, escriba "divagante" en el buscador de la tabla.

iNaturalist oculta algunas posiciones exactas, por ejemplo de especies amenazadas, y muestra en su lugar un punto al azar dentro del mismo cuadro de 0.2 grados (unos 20 km). Un registro oculto cuenta como un segundo lugar solo si todo su cuadro está a más de 10 km.

Se excluyen las algas microscópicas, porque sus registros dependen de uno o dos especialistas. Un primer registro en iNaturalist no prueba que sea la primera llegada. Una especie pudo haber estado presente sin que nadie la registrara.

Las gráficas de especies del sur y del norte usan los conteos de animales vivos descritos arriba.

- **Especies del sur y del norte.** En los años anteriores, las personas de un lado de Point Conception tenían al menos tres veces más probabilidad de verlas que las del otro lado. De las especies que vieron menos de 10 personas en los años anteriores no se conoce la distribución, así que no entran en estas gráficas.
- **Las aves van aparte de la vida marina.** Las gráficas por sitio empiezan con peces, invertebrados y algas. Las aves vuelan lejos tras la comida y pueden ocultar lo que pasa en el agua. Este otoño muchos araos comunes se movieron al sur, así que, con las aves incluidas, las especies del norte no parecen más raras al sur de Point Conception.
- **Las especies de toda la costa sirven de referencia.** Viven a ambos lados de Point Conception. Donde ellas también suben o bajan, el cambio no es propio de las especies del sur o del norte. Puede deberse a mar agitado, al tipo de lugares que visitó la gente o a algo que afecta a toda la vida marina.
- **Mes a mes.** Estas gráficas siempre empiezan en julio de 2026, para que se vea cuándo empezó un cambio. El mes más reciente se compara con los mismos días de los años anteriores.
- **El aumento en el norte destaca.** Del 1 de octubre al 24 de diciembre de 2026, la vida marina del sur se vio al norte de Point Conception 2.26 veces lo normal, y las especies de toda la costa, 1.02 veces. También tratamos cada otoño de 2022 a 2025 como si fuera este. Entonces la vida marina del sur salió entre 0.96 y 1.10 veces lo normal.
- **Esta campaña no explica el aumento.** El aumento empezó antes que el proyecto, que comenzó el 1 de octubre. De julio a septiembre, la vida marina del sur ya estaba en el norte a 1.60 veces lo normal, frente a entre 0.99 y 1.05 veces en los veranos anteriores. Sin las 207 personas que se habían unido al proyecto hasta el 25 de diciembre, la cifra desde el 1 de octubre es 2.16 en lugar de 2.26. Además, 385 personas registraron vida marina en el mismo sitio del norte en ambos otoños. Vieron 2.5 veces más especies del sur que en 2025, pero solo 1.04 veces las de toda la costa.
- **La caída en el sur es menos segura.** En las mismas semanas, la vida marina del norte se vio al sur de Point Conception 0.65 veces lo normal, pero las especies de toda la costa bajaron casi lo mismo, a 0.68 veces. En la prueba con otoños anteriores, la vida marina del norte salió entre 0.64 y 1.41 veces lo normal. El valor más bajo fue el de 2023, que también fue un año de El Niño.
- **En el sur, menos salidas anotaron vida de las pozas de marea.** Una salida es una persona en un sitio un día. Este otoño, el 8% de las salidas al sur de Point Conception anotó tres o más especies comunes de las pozas, frente a entre el 11 y el 22% en los otoños anteriores. El 48% anotó un pez, frente a entre el 25 y el 32%. Quizá la gente fue menos a las pozas y buceó más, o quizá había menos que encontrar en ellas. Estos registros no permiten distinguir una cosa de la otra. Las especies comunes de las pozas, juntas, quedaron en 0.67 veces lo normal en el sur. El alga *Egregia menziesii*, con 0.21 veces, bajó mucho más. En el norte, la proporción de salidas a las pozas no cambió.

## Cómo se encuentran los tipos y las especies más y menos comunes

La pestaña "Más y menos comunes" muestra qué tipos de vida marina, y qué especies, ve la gente con más o menos frecuencia que en los cuatro años anteriores.

- **Tipos de vida marina.** Las especies se agrupan en 49 tipos, como colimbos, babosas de mar o algas kelp, y se suman los avistamientos de cada tipo: uno por persona, especie y sitio. Aquí también cuentan las recién llegadas, así que los peces tropicales contribuyen al aumento de los peces.
- **Los registros sin nombre de especie también cuentan aquí,** siempre que el tipo sea seguro. Un registro que solo dice "colimbos" cuenta como una especie más de colimbo. Uno que solo dice "peces óseos" cuenta en el total, pero para ningún tipo. Sin ellos, un tipo podría parecer más escaso solo porque menos registros recibieron nombre de especie. Del 1 de octubre al 24 de diciembre de 2026 lo tenían 6 de 18 registros de salpas, frente al 77 a 90% en los otoños anteriores. Solo con los nombres de especie, las salpas estarían en 0.06 veces lo normal. Con todos los registros, están en 0.11 veces. Los mismos registros cuentan en la comparación entre animales muertos y vivos.
- **La regla** es la misma que para las muertes, en ambas direcciones: al menos 5 avistamientos vistos o esperados, al menos 1.5 veces por encima o por debajo de lo normal, un intervalo del 95% que no incluya lo normal y un número más allá del de cada uno de los cuatro años anteriores.
- **Cuántos son normales.** Cada año algunos tipos y especies suben o bajan. Por eso la pestaña también muestra cuántos señala la misma regla en cada uno de los cuatro años anteriores. En toda la costa, señala 16 de los 49 tipos del 1 de octubre al 24 de diciembre de 2026, y de 2 a 4 en los otoños anteriores. En una sola zona local, el azar pesa más. En el condado de Orange señala 21 tipos este otoño, pero también entre 5 y 15 en los anteriores.
- **Los dos últimos recuadros de la parte superior de "Ahora"** muestran el tipo que más subió y el que más bajó, entre los que destacan. También dan el número de avistamientos y el que sería normal para el esfuerzo de esta temporada. En un lugar pequeño, un gran cambio puede basarse en pocos avistamientos.
- **La lista de especies** deja fuera las que vieron menos de 10 personas en los años anteriores, porque hay muy poco con que compararlas. Las recién llegadas están en "Cambios de distribución". La gráfica muestra las especies cuyo número de personas cambió más.

## Temperatura del océano

La temperatura superficial diaria a 5 km es de NOAA Coral Reef Watch, leída del almacén público del [High Seas Explorer](https://high-seas.nrp-nautilus.io/). "Agua costera" es el promedio a menos de 50 km de la costa. "Normal" es la climatología de NOAA para 1985–1990 y 1993, por lo que las diferencias incluyen el calentamiento a largo plazo además de El Niño. El índice Niño 3.4 es del Centro de Predicción Climática de NOAA y usa 1991–2020 como normal, así que las dos escalas no son directamente comparables. En el mapa, los colores se suavizan entre celdas y se extienden hasta la línea de costa. Cada franja de la parte superior de la página es una semana completa de agua costera en el lugar elegido, con los mismos colores que el mapa.

La bahía de San Francisco no tiene temperatura aquí. Lo "normal" de NOAA viene de años en que sus datos aún no separaban la bahía del océano. Los datos más nuevos sí lo hacen, así que la bahía parecería 6 a 7 °C demasiado cálida cada julio, con o sin El Niño. La bahía y el mar hasta unos 15 km frente al Golden Gate quedan fuera de todos los promedios, y los registros de dentro de la bahía no muestran temperatura del agua.

## Olas de calor marinas

Una ola de calor marina son al menos 5 días seguidos más cálidos que 9 de cada 10 días como esos de 1985–2012, en el mismo punto y época del año. Una pausa de 1 o 2 días no la termina cuando siguen al menos otros 5 días cálidos. Un solo día cálido nunca es una ola de calor. Es la definición de [Hobday y otros 2016](https://doi.org/10.1016/j.pocean.2015.12.014), como la usa NOAA Coral Reef Watch en su [Marine Heatwave Watch](https://www.coralreefwatch.noaa.gov/product/marine_heatwave/index.php) (versión 1.0.1, celdas de 5 km, cada día).

- **Publicado por NOAA y usado tal cual:** la categoría de cada celda y día, de 1 (moderada) a 5 (más que extrema), la temperatura normal y el límite de cada día del año y, desde el 13 de octubre de 2026, los días que lleva.
- **Calculado aquí, no son productos de NOAA:** cuándo empezó y terminó un evento, su pico, sus grados-día, los días que llevaba antes del 13 de octubre de 2026 y la parte de la costa en ola de calor. El pico es el día más cálido frente a lo normal. Los grados-día suman los grados sobre lo normal de todos los días del evento.
- **Siempre una celda a la vez.** Nunca se suman días de lugares distintos. La "duración típica" es el valor intermedio de todas las celdas en ola de calor. La parte de la costa cuenta solo las celdas con datos.
- **NOAA cuenta desde el primer día cálido.** Sus valores de 1 a 4 días son periodos cálidos que aún no son olas de calor, así que aquí quedan fuera.
- **Qué tan bien coincide nuestra parte.** Nuestras duraciones son iguales a las de NOAA en los 436,566 casos que se pueden comparar (del 13 de octubre al 29 de diciembre de 2026). Las categorías calculadas de nuevo con la temperatura diaria coinciden con las de NOAA en al menos el 99.98% de 7.8 millones de casos (2022 a 2025).
- **Dos valores normales distintos.** La temperatura frente a lo normal usa 1985–1990 y 1993, y las olas de calor usan 1985–2012, así que pueden diferir un poco.
- **El calentamiento a largo plazo también cuenta.** Los años que definen lo normal no cambian. A medida que el océano se calienta, los días de ola de calor son más comunes, con o sin El Niño.
- **Falta un día.** El archivo de NOAA del 29 de febrero de 2024 contiene valores imposibles, así que ese día no tiene datos aquí.

## Clorofila

La clorofila-a es el pigmento verde del plancton vegetal, la base de la cadena alimentaria. Los satélites la estiman a partir del color del mar. La página muestra miligramos por metro cúbico (mg/m³) en celdas de 4 km, como promedios de 7 días, de los sensores VIIRS a través de NOAA CoastWatch.

- **Dos satélites.** Suomi NPP da lo normal (2012–2025) y esta temporada hasta que dejó de funcionar, el 2 de noviembre de 2026. Las semanas siguientes vienen de NOAA-20, en un producto que NOAA llama experimental. En 127 semanas que ambos vieron, NOAA-20 midió un 3% más en promedio. Semanas sueltas pueden diferir un 20%.
- **Comparada como proporción.** Unas pocas manchas verdes tienen muchas veces más clorofila que el resto y dominarían un promedio simple. Por eso cada celda se compara con las mismas semanas de 2012–2025 en escala logarítmica, donde la mitad y el doble son pasos del mismo tamaño. "0.6× lo normal" significa el 60% de la concentración habitual.
- **Las nubes son vacíos, nunca cero.** Lo actual y lo normal se comparan en las mismas celdas. Una semana queda en blanco cuando se pudo ver menos del 30% del agua de un lugar. No se usa ningún producto con vacíos rellenados.
- **Menos segura cerca de la costa.** El lodo y el agua de los ríos pueden parecer clorofila. Los promedios excluyen la bahía de San Francisco y las celdas a menos de 2 km de la costa. El mapa también muestra las celdas cercanas a la costa.
- **Lo que no muestra.** No mide toxinas. No prueba que falte alimento a los animales. No es la velocidad a la que crece el plancton.

## Surgencia

El viento a lo largo de la costa empuja el agua superficial mar adentro, y agua más profunda sube a reemplazarla. Dos índices diarios ([Jacox y otros 2018](https://doi.org/10.1029/2018JC014187)) distinguen dos cosas:

- **CUTI: cuánta agua sube,** en metros cúbicos por segundo por cada metro de costa (m²/s). Por debajo de 0, el agua se hunde.
- **BEUTI: cuánto nitrato trae,** en milimoles por segundo por cada metro de costa (mmol/m/s). Cuando el agua profunda está cálida contiene poco nitrato, así que puede subir mucha agua y aun así alimentar a poco plancton.

Qué conviene saber de ellos:

- **Estimaciones regionales.** Hay un valor por cada grado de latitud, desde la costa hasta 75 km mar adentro. Cada lugar usa las franjas que toca. La bahía de Monterey usa 37° N, que cubre de 36.5 a 37.5° N. Las zonas vecinas pueden compartir una franja y entonces muestran los mismos números.
- **No se miden directamente.** Ambos vienen de modelos del océano y de los vientos. El nitrato se estima a partir de la temperatura del agua que sube, y esa relación puede ser más débil en un año inusual.
- **Lo normal** es el valor intermedio de los mismos 30 días de 1988–2025. El rango gris contiene 8 de cada 10 de esos años.
- **De dos a tres semanas de retraso.** El autor actualiza los archivos cerca de una vez al mes.

## Lluvia

La lluvia que cae en tierra termina en el mar. Los ríos y los desagües pluviales la llevan hasta allí, con lodo y bacterias. Los números son el [registro mensual de NOAA por condado](https://www.ncei.noaa.gov/access/monitoring/climate-at-a-glance/county/time-series) (nClimDiv), usado aquí desde 1950.

- **Qué territorio cuenta.** Cada lugar usa los condados de su costa, promediados según su superficie, con sus montes y valles interiores. Toda la costa son los 15 condados junto al océano, de Del Norte a San Diego. El condado de Monterey pertenece a dos zonas locales: la bahía de Monterey, y Big Sur y San Luis Obispo.
- **Lo normal** es el promedio del mismo mes en 1991–2020.
- **Solo meses completos.** NOAA agrega cada mes alrededor del día 10 del siguiente. Sus datos diarios llegan antes, pero del 1 al 27 de diciembre de 2026 eran cerca de una quinta parte demasiado bajos al compararlos con los mapas de lluvia del [grupo PRISM](https://prism.oregonstate.edu/). Por eso no se usan aquí.
- **Qué tan bien coincide.** De un mes a otro, este registro y PRISM suben y bajan juntos (correlación de 0.98), pero este es cerca de 10% más bajo. Eso casi no cambia la comparación con lo normal, porque lo normal viene del mismo registro.
- **El Niño no siempre trae lluvia.** En el sur de California, de diciembre a marzo cayó el 220% de la lluvia normal en el invierno de El Niño de 1997–98, pero solo el 64% en el de 2015–16.

## Mes a mes: agua y lluvia

Estas gráficas muestran cuánto se alejó cada mes de lo normal, para el agua desde 1985 y para la lluvia desde 1950. Los valores del agua son los promedios mensuales de NOAA de la temperatura descrita arriba.

- **Barras o calendario.** En el calendario cada cuadro es un mes y cada columna es un año. El agua tiene los mismos colores en ambos, del azul oscuro al rojo oscuro pasando por el gris claro. Terminan a 3 °C de lo normal. La lluvia tiene barras verdes y marrones, y los colores de su calendario terminan en una cantidad redonda que no superan al menos 95 de cada 100 meses de ese lugar. Los meses que pasan del límite llevan el color más oscuro. Señala un mes o abre la tabla para ver el número exacto.
- **Promedio de 12 meses.** La línea negra promedia los 12 meses alrededor de cada mes, para que las estaciones se compensen. Por eso termina medio año antes del mes más reciente.
- **El Niño y La Niña.** Las franjas marcan los periodos en que el [índice RONI](https://www.cpc.ncep.noaa.gov/products/analysis_monitoring/enso/roni/) de NOAA estuvo a 0.5 °C o más de lo normal durante al menos cinco trimestres móviles seguidos. El índice compara el Pacífico central con todo el océano tropical, así que el calentamiento a largo plazo por sí solo no cuenta como El Niño. Está listo un mes después que lo demás. Nuestras franjas coinciden con la tabla de NOAA en 921 de 922 meses (1 de enero de 2027).

## Contexto ambiental

Los detalles de cada concentración y de cada avistamiento inusual muestran el mar ese día y en los 7 y 30 días previos. No se usa nada posterior al registro. Una concentración lo muestra para su primer registro y para el más reciente.

- **Dónde.** La temperatura y la ola de calor vienen de la celda de agua costera de 5 km más cercana, a 25 km como máximo. La clorofila es el promedio del agua a menos de 15 km. La surgencia es una estimación regional para la latitud. Cuando iNaturalist oculta el lugar exacto, se usan promedios de toda la zona local, y el panel lo indica.
- **Cuándo.** La clorofila usa solo promedios que ya habían terminado ese día. Los datos de surgencia llegan semanas después, así que los registros nuevos pueden no tenerlos aún. Cada panel indica las fechas, cuánto se pudo ver, qué es lo normal y la fuente.
- **Qué significa.** Son condiciones en el mismo momento y lugar, no la causa de una muerte. Las enfermedades, las toxinas, las tormentas, las redes y los barcos también matan animales.

## Algas tóxicas

Las algas *Pseudo-nitzschia* pueden producir ácido domoico, una toxina que enferma y mata a lobos marinos y aves.

- **Muestras en muelles.** Científicos del programa CalHABMAP (vigilancia y alerta de floraciones de algas nocivas de California) toman muestras de agua en muelles cerca de una vez por semana. Los niveles de vigilancia son 10,000 células del alga por litro y 0.5 ng de ácido domoico por mL. Son los niveles que usa el modelo de NOAA. No son límites para mariscos.
- **Modelo de algas.** C-HARM, un modelo de NOAA CoastWatch con celdas de 3 km, da la probabilidad diaria de que el ácido domoico supere ese nivel, para el mismo día y hasta tres días después. La versión regular se detuvo el 2 de noviembre de 2026, así que el mapa muestra la versión experimental 4. Bajo su escala de colores, el mapa también muestra el último análisis real de toxina de un muelle en el lugar elegido, hasta el día mostrado.
- **Qué tan bien funciona.** Lo comparamos con muestras de siete muelles, de junio de 2024 a diciembre de 2026. Dio una probabilidad media de toxina del 69%, pero solo el 5% de 489 muestras superó el nivel. Cuando indicó más del 80%, lo superaron 2 de 159 muestras. La versión regular dio el mismo resultado. El modelo describe el mar abierto en celdas de 3 km, así que quizá funcione mejor lejos de la costa que en un muelle, pero no pudimos comprobarlo. Use primero las muestras de los muelles.

## Análisis de bacterias en playas

Los condados analizan las playas en busca de bacterias que llegan con las aguas residuales y la escorrentía. Un análisis cuenta como sobre el límite cuando una muestra tiene más de 104 enterococos, 400 coliformes fecales o 10,000 coliformes totales por 100 mL, o más de 1,000 coliformes totales si más de una décima parte son fecales. Son los límites de California para una sola muestra (Code of Regulations, título 17, sección 7958). Muchos laboratorios cuentan *E. coli* en lugar de coliformes fecales, y se le aplica el mismo límite de 400.

- **El estado publica tarde.** Sus resultados llevan unos dos meses de retraso y las últimas semanas están incompletas. Los del condado de Santa Cruz se leen de su propio servidor, que lleva días de retraso.
- **No todos los condados analizan en invierno.** En los dos últimos años, los condados de Humboldt, Mendocino, Sonoma y Marin no reportaron análisis en noviembre ni diciembre.
- **Faltan algunos análisis.** El condado de San Diego también usa una prueba de ADN más rápida. El archivo del estado no la incluye.
- **Más análisis sobre el límite puede significar que se analizó más después de la lluvia,** o en puntos con problemas conocidos, no que el agua esté más sucia en general.
- **Se trata del riesgo para las personas.** No se sabe que estas bacterias causen las muertes que se muestran aquí.

## Qué tener en cuenta

- **Un número bajo no es una buena noticia por sí solo.** Menos reportes de peces muertos no demuestra que hayan muerto menos. Los peces muertos suelen hundirse o ser comidos antes de que alguien los vea. Algunos efectos además llegan tarde: tras la ola de calor marina de 2014–16, la mortandad masiva de abulón rojo en el norte de California ocurrió en 2017 ([Rogers-Bennett y Catton 2019](https://pmc.ncbi.nlm.nih.gov/articles/PMC6803666)).
- **Un solo lugar puede definir lo que parece normal.** En los otoños de 2022, 2024 y 2025, cerca de uno de cada seis reportes de peces muertos vino del lago Merritt, en Oakland, sobre todo salmones.
- **Faltan los registros mar adentro.** El proyecto de iNaturalist cubre una franja a lo largo de la costa.
- **Una campaña puede subir el conteo por sí sola.** El proyecto pide fotografiar animales muertos y marcarlos como tales. Dividir entre el esfuerzo no elimina del todo este efecto. Una señal es más confiable cuando aparece en una especie y no en otras parecidas. Lo comprobamos el 25 de diciembre de 2026. Los propios observadores habían marcado el 37% de los animales muertos, como en los otoños anteriores (del 35 al 42%), así que el aumento no se debe a que otras personas marquen más. Sin las 207 personas del proyecto, 12 de las 14 especies señaladas lo seguirían estando. Pero todos los reportes juntos serían 1.1 veces lo normal en lugar de 1.3 veces.
- **Las semanas recientes salen bajas.** Muchos registros se marcan como "Muerto" días o semanas después de subirse.
- **Las conchas son comunes.** Los moluscos y erizos muertos suelen ser conchas vacías que pueden ser antiguas.
- **Algunas ubicaciones están difuminadas.** iNaturalist oculta el lugar exacto de especies sensibles como el abulón. Aquí no tienen condado ni temperatura del agua.
- **Se revisan muchas especies a la vez,** así que algunas señales pueden deberse al azar.

## Fuentes

| Qué | Fuente | Unidad y detalle | Se compara con |
|---|---|---|---|
| Animales y algas | iNaturalist | Registros y personas, cada día | Mismas fechas de los cuatro años anteriores |
| Distribución habitual | OBIS y GBIF | Latitud, cuadros de 0.5° | Registros hasta 2025 |
| Borde norte del mapa de distribución | Lista Roja de la UICN 2025 | Latitud, celdas de 250 km² | Avistamientos de esta temporada |
| Temperatura del agua | NOAA Coral Reef Watch 3.1 | °C, 5 km, cada día | 1985–1990 y 1993 |
| Olas de calor marinas: categoría, días que llevan | NOAA Coral Reef Watch, Marine Heatwave Watch 1.0.1 | De 1 a 5, días, 5 km, cada día | 1985–2012, 9 de cada 10 días |
| Olas de calor marinas: inicio, fin, pico, grados-día | Calculado aquí con los valores diarios de NOAA | °C y °C × días, una celda de 5 km | 1985–2012, promedio |
| Clorofila-a | NOAA CoastWatch, VIIRS en Suomi NPP y NOAA-20 | mg/m³, 4 km, 7 días | Mismas semanas de 2012–2025 |
| Agua que sube (CUTI) | Jacox y otros 2018 | m²/s, 1° de latitud, cada día | Mismos 30 días de 1988–2025 |
| Nitrato que trae (BEUTI) | Jacox y otros 2018 | mmol/m/s, 1° de latitud, cada día | Mismos 30 días de 1988–2025 |
| Lluvia | NOAA, nClimDiv por condado | mm, 15 condados, cada mes | Mismo mes de 1991–2020 |
| Niño 3.4 | NOAA Climate Prediction Center | °C, cada semana | 1991–2020 |
| Periodos de El Niño y La Niña (RONI) | NOAA Climate Prediction Center | °C, cada tres meses | 1991–2020 |
| Algas tóxicas en muelles | CalHABMAP y SCCOOS | Células por litro y ng/mL, casi cada semana | 10,000 células por litro, 0.5 ng/mL |
| Modelo de floraciones | NOAA CoastWatch, C-HARM 4 | Probabilidad en %, 3 km, cada día | Experimental, ver arriba |
| Bacterias en playas | State Water Board, condado de Santa Cruz | Bacterias por 100 mL | Límites de California por muestra |

iNaturalist, sus observadores e identificadores (las fotos conservan sus licencias). NOAA Coral Reef Watch v3.1. NOAA Climate Prediction Center. NOAA National Centers for Environmental Information, [Climate at a Glance: County Time Series](https://www.ncei.noaa.gov/access/monitoring/climate-at-a-glance/county/time-series). [NOAA CoastWatch](https://coastwatch.noaa.gov/cwn/products/noaa-viirs-chlorophyll-concentration.html). [Índices de surgencia costera](https://mjacox.com/upwelling-indices/) de Michael Jacox y otros. Ocean Biodiversity Information System ([OBIS](https://obis.org)). [GBIF.org](https://www.gbif.org). World Register of Marine Species ([WoRMS](https://www.marinespecies.org)). UICN 2025, [The IUCN Red List of Threatened Species](https://www.iucnredlist.org), versión 2025-2, solo para uso no comercial, consultada el 31 de diciembre de 2026 en la [copia pública](https://s3-west.nrp-nautilus.io/public-iucn/iucn-ranges-2025/README.md) del Boettiger Lab, UC Berkeley. [CalHABMAP](https://calhabmap.org), a través del Southern California Coastal Ocean Observing System. [C-HARM](https://coastwatch.pfeg.noaa.gov/erddap/griddap/wvcharmV4_0day.html), NOAA CoastWatch. Análisis de playas: [California State Water Resources Control Board](https://data.ca.gov/dataset/surface-water-fecal-indicator-bacteria-results) y County of Santa Cruz Environmental Health. Las áreas marinas protegidas y las regiones provienen de las aplicaciones CalCoast. Línea de costa: U.S. Census Bureau y Natural Earth. Fondos del mapa: Esri, National Geographic y sus socios. Método de mortalidad: Ellis-Soto y otros, *[Global monitoring of wildlife mortality through participatory science in near-real time](https://doi.org/10.1002/fee.70087)*, Frontiers in Ecology and the Environment, 2026.
