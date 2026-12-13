# Gasto_defensa
Trabajo en equipo de programación y manejo de datos

En la carpeta /scripts estarán los scripts para el trabajo e iremos añadiendo más.

En la carpeta /datos/brutos estarán los datos recién descargados de Eurostat sin tratar:

- gasto_defensa_ue.csv
- gasto_publico_ue.csv
- pib_componentes_ue.csv -> Componentes del PIB, incluye el PIB total (na_item = B1GQ)
- poblacion_ue.csv -> Población de la Unión Europea
- SIPRI-Milex-data-1949-2025_v1.2.xlsx (Datos de todos los paises de gasto militar)

En la carpeta /datos/limpios estarán los datos ya tratados y filtrados,
de esta manera no perdemos los datos originales y no tenemos que estar descargando varias veces.

## Eurostat
Columnas:
- freq (A): frecuencia anual
- unit (porcentaje, millones de euros, etc.): medida en la que están los datos
- sector (S13 total administraciones públicas, S1311 administración central, S1312 administraciones regionales (comunidades autónomas), S1313 administración local (ayuntamientos y diputaciones), S1314 seguridad social): nivel de gobierno
- cofog99 (GF02 gasto en defensa, otros codigos otrso gastos): función del gasto, es decir, en qué se gasta
- na_item: tipo de gasto según la contabilidad nacional
- geo: país o agregado (por ejemplo EU27_2020)
- TIME_PERIOD: año
- values: valor
- sex: género (M/F/T = total)

Indice de codigos (sacados con la IA): 

cofog99: funciones del gasto (10 grandes + total)

GF01: servicios públicos generales (administración, deuda pública, investigación básica)
GF02: defensa
GF03: orden público y seguridad (policía, bomberos, justicia, prisiones)
GF04: asuntos económicos (transporte y carreteras, energía, agricultura, I+D)
GF05: protección del medio ambiente
GF06: vivienda y servicios comunitarios
GF07: sanidad
GF08: ocio, cultura y religión
GF09: educación
GF10: protección social (pensiones, desempleo, familia, exclusión social)
TOTAL: gasto total, para calcular pesos

Subniveles de defensa (por si los ves en los datos)

GF021: defensa militar
GF022: defensa civil
GF023: ayuda militar al exterior
GF024: I+D en defensa
GF025: defensa n.c.o.p.

Otros subniveles que pueden aparecer

GF0451: transporte por carretera
GF0701 a GF0707: sanidad (productos médicos, servicios hospitalarios, salud pública...)
GF1002: vejez (pensiones)

sector

S13: total administraciones públicas
S1311: administración central
S1312: administraciones regionales
S1313: administración local
S1314: seguridad social

na_item (gov_10a_exp)

TE: gasto total
D1: remuneración de empleados
P2: consumo intermedio
P51G: formación bruta de capital fijo (inversión)
D3PAY: subvenciones
D41PAY: intereses
D62PAY: prestaciones sociales en dinero
D632PAY: prestaciones sociales en especie

na_item (nama_10_gdp)

B1GQ: PIB a precios de mercado
P3: consumo final
P3_S13: consumo de las administraciones públicas
P5G: formación bruta de capital (inversión total)
P51G: formación bruta de capital fijo
P6: exportaciones
P7: importaciones
B11: saldo exterior de bienes y servicios

unit

PC_GDP: porcentaje del PIB
PC_TOT: porcentaje del gasto público total
MIO_EUR: millones de euros (gasto público)
CP_MEUR: millones de euros a precios corrientes (PIB)
MIO_NAC: millones de moneda nacional
CP_EUR_HAB: euros por habitante a precios corrientes
CLV_PCH_PRE: crecimiento real respecto al año anterior
NR: número de personas (población)

Otros
freq: A (anual)
sex: T (total), M (hombres), F (mujeres)
age: TOTAL (todas las edades)
geo: códigos de país de dos letras (ES, FR, DE, IT, PL...) y agregados como EU27_2020 (UE-27) y EA20 (zona euro)

## SIPRI

Excel con datos de todos los paises del mundo y varias paginas.

Las que necesitariamos para conseguir los mismos datos seria: 
(Current US$, Share of GDP, Per Capita, Share of Gob Spending)

## TED

Ted es de la union europea para los contratos adjudicados y en proceso.
Estos los descargue de la web ya que no tienen api.
Descargue todos los contratos de defensa (creo que desde 2018).

columnas:
- Notice publication number: identificador
- Country: Pais que compra
- Activity of contracting Authority: Que hace el ministerio o entidad gubernamental que lo compra
- Publication Date: cuando se publico
- Currency: mondeda 
- Country.1: Pais de la empresa que gano el contrato
- Estimatres Value Excluding tax: lo que creen que costara o presupuesto
- Notice type: Etapa en el que se encuentra
- Official name: de quien compra
- Corporate Body: muy pocos pero en caso que no no sea un pais
- Main nature of contract: que se solicito (suministros, contruccion, armas, etc)
- Value of tender: Lo que se termino adjudicando

Notas: 
- value of tender tengo entendido que es a lo que se llego en el acuerdo la web es rara por lo que despues habra que comprobar con el proceso en el que esta y el valor presupuestado
- Hay valores qu efalta o informacion incompleta
- Hay celdas con datos repetidos y es por que son la cantidad de lotes





