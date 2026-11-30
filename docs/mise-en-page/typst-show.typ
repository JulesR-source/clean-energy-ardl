// Transmet les informations de l'en-tête YAML de rapport.qmd à la fonction revue()
#show: doc => revue(
$if(title)$
  title: [$title$],
$endif$
$if(subtitle)$
  subtitle: [$subtitle$],
$endif$
$if(by-author)$
  authors: ($for(by-author)$[$it.name.literal$],$endfor$),
$endif$
$if(rubrique)$
  rubrique: [$rubrique$],
$endif$
$if(revue-nom)$
  revue-nom: [$revue-nom$],
$endif$
$if(revue-detail)$
  revue-detail: "$revue-detail$",
$endif$
$if(titre-court)$
  titre-court: [$titre-court$],
$endif$
$if(pied)$
  pied: "$pied$",
$endif$
$if(correspondance)$
  correspondance: [$correspondance$],
$endif$
  doc,
)
