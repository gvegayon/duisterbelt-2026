-- Marks every slide from the `# Appendix` header on as uncounted, so the
-- slide numbers stop at the main talk. Runs before Quarto builds the slides.
function Pandoc(doc)
  local appendix = false
  for _, block in ipairs(doc.blocks) do
    if block.t == "Header" and block.level <= 2 then
      if block.level == 1 and block.identifier == "appendix" then
        appendix = true
      end
      if appendix then
        block.attributes["visibility"] = "uncounted"
      end
    end
  end
  return doc
end
