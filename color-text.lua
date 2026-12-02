function Span(el)
  local color = el.attributes['color']
  if color then
    if FORMAT:match 'html' then
      -- Wrap in HTML span
      return pandoc.RawInline('html', '<span style="color:' .. color .. ';">' .. pandoc.utils.stringify(el.content) .. '</span>')
    elseif FORMAT:match 'docx' then
      -- Inject OpenXML color formatting for Word
      local hex = color == 'red' and 'FF0000' or color:gsub('#', '')
      local xml = '<w:r><w:rPr><w:color w:val="' .. hex .. '"/></w:rPr><w:t xml:space="preserve">' .. pandoc.utils.stringify(el.content) .. '</w:t></w:r>'
      return pandoc.RawInline('openxml', xml)
    end
  end
end
