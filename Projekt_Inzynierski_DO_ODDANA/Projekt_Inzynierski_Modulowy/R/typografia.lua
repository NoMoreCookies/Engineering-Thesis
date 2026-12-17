-- Twarde spacje w tekście; kod, wzory i dane wykresów pozostają bez zmian.
function Inlines(elementy)
  for i = 1, #elementy - 2 do
    local wyraz = elementy[i]
    local odstep = elementy[i + 1]
    local nastepny = elementy[i + 2]
    if wyraz.t == 'Str' and odstep.t == 'Space' then
      local jednoliterowy = wyraz.text:match('^[aAiIoOuUwWzZ]$')
      local jednostka = nastepny.t == 'Str' and
        (wyraz.text:match('^%d+[,.]?%d*$') and
          (nastepny.text == 'mld' or nastepny.text == 'mln' or nastepny.text == 'USD'))
      local waluta = wyraz.text == 'mld' and nastepny.t == 'Str' and nastepny.text == 'USD'
      if jednoliterowy or jednostka or waluta then
        elementy[i + 1] = pandoc.Str('\u{00A0}')
      end
    end
  end
  return elementy
end
