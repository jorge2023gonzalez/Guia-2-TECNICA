// SERVICIO NACIONAL DE APRENDIZAJE - SENA
// Centro de Materiales y Ensayos - Bogotá D.C.
// Programa: Procesamiento de Datos para Modelos de Inteligencia Artificial
// Guía de Aprendizaje N° 2: SQL, NoSQL, Análisis Exploratorio de Datos (EDA)
// Sección 2.3: Actividades de Apropiación del Conocimiento (MongoDB)
// Integrantes: jorge, marjorie, rafael
// Ficha: 3533558


// 1. Título y año de las películas estrenadas en 1994, sin _id, y conteo total
db.movies.find(
  { year: 1994 },
  { _id: 0, title: 1, year: 1 }
);
db.movies.countDocuments({ year: 1994 });

// 2. Películas en las que actúa Tom Hanks
db.movies.find(
  { cast: "Tom Hanks" },
  { _id: 0, title: 1, year: 1, cast: 1 }
);

// 3. Películas en las que actúan a la vez Tom Hanks y Meg Ryan
db.movies.find(
  { cast: { $all: ["Tom Hanks", "Meg Ryan"] } },
  { _id: 0, title: 1, year: 1, cast: 1 }
);

// 4. Películas de Science Fiction estrenadas desde el año 2000
db.movies.find(
  { genres: "Science Fiction", year: { $gte: 2000 } },
  { _id: 0, title: 1, year: 1, genres: 1 }
);

// 5. Películas que sean a la vez de los géneros Science Fiction y Action
db.movies.find(
  { genres: { $all: ["Science Fiction", "Action"] } },
  { _id: 0, title: 1, year: 1, genres: 1 }
);

// 6. Cantidad de películas con exactamente 2 géneros y cantidad sin ningún género
db.movies.countDocuments({ genres: { $size: 2 } });

db.movies.countDocuments({
  $or: [
    { genres: { $size: 0 } },
    { genres: { $exists: false } }
  ]
});

// 7. Películas cuyo título empieza por "The "
db.movies.find(
  { title: { $regex: "^The " } },
  { _id: 0, title: 1, year: 1 }
);

// 8. Películas con 20 o más actores en el reparto
db.movies.find(
  { $expr: { $gte: [{ $size: { $ifNull: ["$cast", []] } }, 20] } },
  { _id: 0, title: 1, year: 1, totalActores: { $size: "$cast" } }
);

// 9. Películas desde 2020 en adelante, más reciente a más antigua (top 5)
db.movies.find(
  { year: { $gte: 2020 } },
  { _id: 0, title: 1, year: 1 }
).sort({ year: -1, title: 1 }).limit(5);

// 10. Número de películas por década ordenadas cronológicamente
db.movies.aggregate([
  {
    $group: {
      _id: { $subtract: ["$year", { $mod: ["$year", 10] }] },
      total_peliculas: { $sum: 1 }
    }
  },
  { $project: { _id: 0, decada: "$_id", total_peliculas: 1 } },
  { $sort: { decada: 1 } }
]);

// 11. Los diez géneros más frecuentes
db.movies.aggregate([
  { $unwind: "$genres" },
  { $group: { _id: "$genres", total: { $sum: 1 } } },
  { $sort: { total: -1 } },
  { $limit: 10 }
]);

// 12. Los diez actores que aparecen en más películas
db.movies.aggregate([
  { $unwind: "$cast" },
  { $group: { _id: "$cast", peliculas: { $sum: 1 } } },
  { $sort: { peliculas: -1 } },
  { $limit: 10 }
]);

// 13. Las tres películas con más actores en el reparto
db.movies.aggregate([
  {
    $project: {
      _id: 0,
      title: 1,
      year: 1,
      cantidad_actores: { $size: { $ifNull: ["$cast", []] } }
    }
  },
  { $sort: { cantidad_actores: -1 } },
  { $limit: 3 }
]);

// 14. Identificar el año con más películas del conjunto de datos
db.movies.aggregate([
  { $group: { _id: "$year", total_peliculas: { $sum: 1 } } },
  { $sort: { total_peliculas: -1 } },
  { $limit: 1 }
]);

// 15. Títulos repetidos y los cinco más repetidos con sus años
db.movies.aggregate([
  {
    $group: {
      _id: "$title",
      repeticiones: { $sum: 1 },
      anios: { $push: "$year" }
    }
  },
  { $match: { repeticiones: { $gt: 1 } } },
  { $sort: { repeticiones: -1 } },
  { $limit: 5 }
]);

// 16. Promedio de actores por película en cada década
db.movies.aggregate([
  {
    $group: {
      _id: { $subtract: ["$year", { $mod: ["$year", 10] }] },
      promedio_actores: { $avg: { $size: { $ifNull: ["$cast", []] } } },
      total_peliculas: { $sum: 1 }
    }
  },
  {
    $project: {
      _id: 0,
      decada: "$_id",
      promedio_actores: { $round: ["$promedio_actores", 2] },
      total_peliculas: 1
    }
  },
  { $sort: { decada: 1 } }
]);

// 17. Género más frecuente de cada década (doble agrupación + $first)
db.movies.aggregate([
  { $unwind: "$genres" },
  {
    $group: {
      _id: {
        decada: { $subtract: ["$year", { $mod: ["$year", 10] }] },
        genero: "$genres"
      },
      conteo: { $sum: 1 }
    }
  },
  { $sort: { "_id.decada": 1, conteo: -1 } },
  {
    $group: {
      _id: "$_id.decada",
      genero_principal: { $first: "$_id.genero" },
      peliculas: { $first: "$conteo" }
    }
  },
  { $sort: { _id: 1 } }
]);

// 18. Compañeros de reparto más frecuentes de Tom Hanks (excluyéndolo a él)
db.movies.aggregate([
  { $match: { cast: "Tom Hanks" } },
  { $unwind: "$cast" },
  { $match: { cast: { $ne: "Tom Hanks" } } },
  { $group: { _id: "$cast", colaboraciones: { $sum: 1 } } },
  { $sort: { colaboraciones: -1 } },
  { $limit: 10 }
]);

// 19. Clasificación por número de actores con $bucket
db.movies.aggregate([
  {
    $project: {
      num_actores: { $size: { $ifNull: ["$cast", []] } }
    }
  },
  {
    $bucket: {
      groupBy: "$num_actores",
      boundaries:,
      default: "100 o más",
      output: { total_peliculas: { $sum: 1 } }
    }
  }
]);

// 20. Primer año, último año y total por género (> 500 películas)
db.movies.aggregate([
  { $unwind: "$genres" },
  {
    $group: {
      _id: "$genres",
      primer_anio: { $min: "$year" },
      ultimo_anio: { $max: "$year" },
      total_peliculas: { $sum: 1 }
    }
  },
  { $match: { total_peliculas: { $gt: 500 } } },
  { $sort: { total_peliculas: -1 } }
]);

// 21. Consulta múltiple con $facet (décadas, top 5 géneros, con miniatura)
db.movies.aggregate([
  {
    $facet: {
      peliculas_por_decada: [
        { $group: { _id: { $subtract: ["$year", { $mod: ["$year", 10] }] }, total: { $sum: 1 } } },
        { $sort: { _id: 1 } }
      ],
      cinco_generos_principales: [
        { $unwind: "$genres" },
        { $group: { _id: "$genres", total: { $sum: 1 } } },
        { $sort: { total: -1 } },
        { $limit: 5 }
      ],
      con_miniatura: [
        { $match: { thumbnail: { $exists: true, $ne: null, $ne: "" } } },
        { $count: "total_con_thumbnail" }
      ]
    }
  }
]);

// 22. Índice de texto sobre title y extract, y búsqueda de "alien" por relevancia
db.movies.createIndex({ title: "text", extract: "text" });
db.movies.find(
{ $text: { $search: "alien" } },
{ _id: 0, title: 1, year: 1, score: { $meta: "textScore" } }
).sort({ score: { $meta: "textScore" } });
// 23. Construir colección actors mediante $out
db.movies.aggregate([
{ $unwind: "$cast" },
{
$group: {
_id: "$cast",
num_peliculas: { $sum: 1 },
primer_anio: { $min: "$year" },
ultimo_anio: { $max: "$year" }
}
},
{
$project: {
_id: 0,
nombre: "$_id",
num_peliculas: 1,
primer_anio: 1,
ultimo_anio: 1
}
},
{ $out: "actors" }
]);
// 24. Ficha de Keanu Reeves desde actors con títulos mediante $lookup
db.actors.aggregate([
{ $match: { nombre: "Keanu Reeves" } },
{
$lookup: {
from: "movies",
localField: "nombre",
foreignField: "cast",
as: "filmografia"
}
},
{
$project: {
_id: 0,
nombre: 1,
num_peliculas: 1,
primer_anio: 1,
ultimo_anio: 1,
titulos: "$filmografia.title"
}
}
]);

// 25. Acumulado de películas por año desde 1990 con $setWindowFields
db.movies.aggregate([
{ $match: { year: { $gte: 1990 } } },
{ $group: { _id: "$year", peliculas_anio: { $sum: 1 } } },
{
$setWindowFields: {
sortBy: { _id: 1 },
output: {
acumulado_peliculas: {
$sum: "$peliculas_anio",
window: { documents: ["unbounded", "current"] }
}
}
}
},
{ $project: { _id: 0, anio: "$_id", peliculas_anio: 1, acumulado_peliculas: 1 } }
]);

// 26. Añadir campo decada calculado a partir de year (pipeline de actualización)
db.movies.updateMany(
{ year: { $exists: true } },
[
{
$set: {
decada: { $subtract: ["$year", { $mod: ["$year", 10] }] }
}
}
]
);

// 27. Añadir sinReparto: true o nActores según corresponda
db.movies.updateMany(
{},
[
{
$set: {
sinReparto: {
$cond: {
if: { $eq: [{ $size: { $ifNull: ["$cast", []] } }, 0] },
then: true,
else: "$$REMOVE"
}
},
nActores: {
$cond: {
if: { $gt: [{ $size: { $ifNull: ["$cast", []] } }, 0] },
then: { $size: "$cast" },
else: "$$REMOVE"
}
}
}
}
]
);

// 28. Añadir "Clásico" (< 1930) con $addToSet y quitar "Silent" (>= 2000) con $pull
db.movies.updateMany(
{ year: { $lt: 1930 } },
{ $addToSet: { genres: "Clásico" } }
);
db.movies.updateMany(
{ year: { $gte: 2000 } },
{ $pull: { genres: "Silent" } }
);

// 29. Eliminar los campos thumbnail, thumbnail_width y thumbnail_height
db.movies.updateMany(
{},
{
$unset: {
thumbnail: "",
thumbnail_width: "",
thumbnail_height: ""
}
}
);

// 30. Eliminar películas sin reparto ni géneros y confirmar cuántas se borraron
const resultadoBorrado = db.movies.deleteMany({
$and: [
{ $or: [{ cast: { $exists: false } }, { cast: { $size: 0 } }] },
{ $or: [{ genres: { $exists: false } }, { genres: { $size: 0 } }] }
]
});
print("Películas eliminadas: " + resultadoBorrado.deletedCount);