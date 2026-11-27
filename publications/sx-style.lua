function Pandoc(doc)
  doc = pandoc.utils.citeproc(doc)
  return doc:walk({
    Cite = function(cite)
      local xs = cite.content
      for i = #xs - 2, 1, -1 do
        if xs[i].t == "Str" and xs[i].text == "Xiao,"
          and xs[i + 1].t == "Space"
          and xs[i + 2].t == "Str"
          and xs[i + 2].text:match("^S%.[,;]?$") then
          local suffix = xs[i + 2].text:sub(3)
          xs[i] = pandoc.Strong({
            pandoc.Str("Xiao,"),
            pandoc.Space(),
            pandoc.Str("S.")
          })
          xs:remove(i + 1)
          xs:remove(i + 1)
          if suffix ~= "" then
            xs:insert(i + 1, pandoc.Str(suffix))
          end
        end
      end
      cite.content = xs
      return cite
    end
  })
end