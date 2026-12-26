## Qué muestra

Este panel coloca los registros de iNaturalist de la costa de California junto a la temperatura diaria del océano y a muestras de agua. Señala animales hallados muertos con más frecuencia de lo habitual, especies que aparecen donde rara vez o nunca se habían registrado y vida marina que la gente ve con más o menos frecuencia que antes. Cubre las mismas regiones y especies marinas que el proyecto [El Niño Watch California](https://www.inaturalist.org/projects/el-nino-watch-california-2026-2027), desde el 1 de octubre de 2026. Se excluyen las especies de agua dulce y de tierra que el proyecto también acepta, como las carpas y los cangrejos de río. Los colimbos, los zambullidores y las tortugas laúd no están en el proyecto, pero aquí sí se cuentan.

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

Las especies del sur empezaron a llegar en julio de 2026. Por eso cada especie vista desde el 1 de julio se compara con todos los registros de iNaturalist de la misma región anteriores a esa fecha. Aparece en la lista si tenía cinco o menos, o si al menos tres personas la han registrado más veces esta temporada que en todos los años anteriores juntos. **Conocidas de más al sur** significa que la mayoría de sus registros previos en California, y al menos seis, vienen de regiones más al sur, o que tenía más registros en el Pacífico mexicano que en toda California. **La más al norte en iNaturalist** significa que ningún registro previo de esa especie en iNaturalist está más al norte en la costa oeste de Norteamérica. El conteo de museos y muestreos viene de GBIF, sin los registros de iNaturalist. No se cuentan los muestreos que buscaron la especie y no la encontraron.

**Un solo lugar** significa que todos los registros confirmados de la especie en esa región desde el 1 de julio están a menos de 10 km entre sí. Si no, dice **Varios lugares**. Un solo lugar puede ser un animal extraviado (divagante), unos pocos animales en un mismo punto o el primero de muchos. Los registros no permiten saber cuál. Las palabras **posible divagante** se añaden solo a animales nuevos o raros en la región que además se conocen de más al sur, o que nunca se habían registrado tan al norte. Un ave o una ballena puede visitar varios lugares, así que varios lugares no prueban que haya varios animales. La etiqueta cambia sola cuando otras personas encuentran la especie en otro sitio. Nunca quita un registro ni cambia un conteo. Para ver los posibles divagantes, escribe "divagante" en el buscador de la tabla.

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

## Algas tóxicas

Las algas *Pseudo-nitzschia* pueden producir ácido domoico, una toxina que enferma y mata a lobos marinos y aves.

- **Muestras en muelles.** Científicos del programa CalHABMAP (vigilancia y alerta de floraciones de algas nocivas de California) toman muestras de agua en muelles cerca de una vez por semana. Los niveles de vigilancia son 10,000 células del alga por litro y 0.5 ng de ácido domoico por mL. Son los niveles que usa el modelo de NOAA. No son límites para mariscos.
- **Modelo de algas.** C-HARM, un modelo de NOAA CoastWatch con celdas de 3 km, da la probabilidad diaria de que el ácido domoico supere ese nivel, para el mismo día y hasta tres días después. La versión regular se detuvo el 2 de noviembre de 2026, así que el mapa muestra la versión experimental 4. Bajo su escala de colores, el mapa también muestra el último análisis real de toxina de un muelle en el lugar elegido, hasta el día mostrado.
- **Qué tan bien funciona.** Lo comparamos con muestras de siete muelles, de junio de 2024 a diciembre de 2026. Dio una probabilidad media de toxina del 69%, pero solo el 5% de 489 muestras superó el nivel. Cuando indicó más del 80%, lo superaron 2 de 159 muestras. La versión regular dio el mismo resultado. El modelo describe el mar abierto en celdas de 3 km, así que quizá funcione mejor lejos de la costa que en un muelle, pero no pudimos comprobarlo. Usa primero las muestras de los muelles.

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

iNaturalist, sus observadores e identificadores (las fotos conservan sus licencias). NOAA Coral Reef Watch v3.1. NOAA Climate Prediction Center. GBIF.org. [CalHABMAP](https://calhabmap.org), a través del Southern California Coastal Ocean Observing System. [C-HARM](https://coastwatch.pfeg.noaa.gov/erddap/griddap/wvcharmV4_0day.html), NOAA CoastWatch. Análisis de playas: [California State Water Resources Control Board](https://data.ca.gov/dataset/surface-water-fecal-indicator-bacteria-results) y County of Santa Cruz Environmental Health. Las áreas marinas protegidas y las regiones provienen de las aplicaciones CalCoast. Línea de costa: U.S. Census Bureau y Natural Earth. Fondos del mapa: Esri, National Geographic y sus socios. Método de mortalidad: Ellis-Soto y otros, *[Global monitoring of wildlife mortality through participatory science in near-real time](https://doi.org/10.1002/fee.70087)*, Frontiers in Ecology and the Environment, 2026.
