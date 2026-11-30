-- Encadrés du rapport (filtre Quarto) : trois sortes de blocs, écrits
-- simplement dans rapport.qmd :
--   ::: {.encadre titre="Résultats clés"}   encadré vert pâle avec un titre
--       (ajouter flottant="oui" pour qu'il se place en haut ou en bas de colonne)
--   ::: {.resume}                           boîte du résumé
--   ::: {.note-tableau}                     note sous un tableau (sources, lecture)
--   ::: retour                              ligne « ↩ Retour » sous le titre d'une
--       annexe (elle reste collée au titre et au début de l'annexe)
-- En PDF (Typst), chaque bloc appelle la fonction du même nom définie dans
-- typst-template.typ. En HTML, le bloc garde sa classe : web.css le met en forme.
local SORTES = { "encadre", "resume", "note-tableau", "retour" }

local function sorte(el)
  for _, s in ipairs(SORTES) do
    if el.classes:includes(s) then return s end
  end
  return nil
end

function Div(el)
  local s = sorte(el)
  if s == nil then return nil end
  local titre = el.attributes["titre"]
  if quarto.doc.is_format("typst") then
    local ouverture
    if s == "encadre" then
      if titre then
        ouverture = '#encadre(titre: "' .. titre:gsub('"', '\\"') .. '")['
      else
        ouverture = "#encadre["
      end
    elseif s == "resume" then
      ouverture = "#resume["
    elseif s == "retour" then
      ouverture = "#retour["
    else
      ouverture = "#note-tableau["
    end
    -- flottant="oui" : l'encadré se place en haut ou en bas de colonne
    -- (comme une figure), pour ne pas être coupé entre deux colonnes.
    local flottant = el.attributes["flottant"] == "oui"
    if flottant then
      ouverture = "#place(auto, float: true, clearance: 1em)[" .. ouverture
    end
    local blocs = pandoc.List({ pandoc.RawBlock("typst", ouverture) })
    blocs:extend(el.content)
    blocs:insert(pandoc.RawBlock("typst", flottant and "]]" or "]"))
    return blocs
  end
  if titre then
    el.content:insert(1, pandoc.Para({ pandoc.Strong({ pandoc.Str(titre) }) }))
  end
  return el
end
