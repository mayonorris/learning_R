-- Espaces insécables de la typographie française.
-- Dans le texte des pages, l'espace qui suit « et celle qui précède », :, ;,
-- ? ou ! devient insécable. Sans cela, le navigateur peut renvoyer un « » »
-- ou un « : » seul au début de la ligne suivante, surtout sur téléphone.
-- Le code (en ligne ou en bloc) n'est pas modifié.

local INSECABLE = "\u{00A0}"

local function blanc(e)
  return e and (e.t == "Space" or e.t == "SoftBreak")
end

local function finit_par_ouvrant(e)
  return e and e.t == "Str" and e.text:sub(-2) == "«"
end

local function commence_par_signe(e)
  if not (e and e.t == "Str") then return false end
  return e.text:sub(1, 2) == "»" or e.text:match("^[:;?!]") ~= nil
end

function Inlines(inlines)
  for i = 1, #inlines do
    if blanc(inlines[i]) and (finit_par_ouvrant(inlines[i - 1]) or commence_par_signe(inlines[i + 1])) then
      inlines[i] = pandoc.Str(INSECABLE)
    end
  end
  return inlines
end
