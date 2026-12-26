/*
   Copyright 2018-2025 Tatsuya Yamasaki.

   Licensed under the Apache License, Version 2.0 (the "License");
   you may not use this file except in compliance with the License.
   You may obtain a copy of the License at

       http://www.apache.org/licenses/LICENSE-2.0

   Unless required by applicable law or agreed to in writing, software
   distributed under the License is distributed on an "AS IS" BASIS,
   WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
   See the License for the specific language governing permissions and
   limitations under the License.
*/

#include <array>
#include <meevax/kernel/boolean.hpp>
#include <meevax/kernel/eof.hpp>
#include <meevax/kernel/error.hpp>
#include <meevax/kernel/number.hpp>
#include <meevax/kernel/textual_input_port.hpp>

namespace meevax::inline kernel
{
  auto character::utf8() const -> std::string
  {
    auto chars = std::array<char, 5>();

    if (codepoint <= 0x7F)
    {
      return std::string(1, codepoint & 0x7F);
    }
    else if (codepoint <= 0x7FF)
    {
      chars[1] = 0x80 | (codepoint >>  0 & 0x3F);
      chars[0] = 0xC0 | (codepoint >>  6 & 0x1F);
    }
    else if (codepoint <= 0xFFFF)
    {
      chars[2] = 0x80 | (codepoint >>  0 & 0x3F);
      chars[1] = 0x80 | (codepoint >>  6 & 0x3F);
      chars[0] = 0xE0 | (codepoint >> 12 & 0x0F);
    }
    else if (codepoint <= 0x10FFFF)
    {
      chars[3] = 0x80 | (codepoint >>  0 & 0x3F);
      chars[2] = 0x80 | (codepoint >>  6 & 0x3F);
      chars[1] = 0x80 | (codepoint >> 12 & 0x3F);
      chars[0] = 0xF0 | (codepoint >> 18 & 0x07);
    }
    else
    {
      chars[2] = std::char_traits<char_type>::to_char_type(0xEF);
      chars[1] = std::char_traits<char_type>::to_char_type(0xBF);
      chars[0] = std::char_traits<char_type>::to_char_type(0xBD);
    }

    return chars.data();
  }

  auto operator >>(std::istream & is, character & datum) -> std::istream &
  {
    if (take_character_from(is) != '#' or take_character_from(is) != '\\')
    {
      throw read_error(make<string>("expected a character literal"), unit);
    }
    else if (auto const c = peek_character_from(is); c.is_eof())
    {
      throw read_error(make<string>("incomplete character literal"), unit);
    }
    else if (is_special_character(peek_character_from(is, 1))) // #\<character>
    {
      datum = take_character_from(is);
    }
    else if (c == 'x') // #\x<hex scalar value>
    {
      take_character_from(is); // x

      auto const digits = take_token_from(is);

      auto scalar = 0u;

      if (auto const [end, error] = std::from_chars(digits.data(), digits.data() + digits.size(), scalar, 16);
          error != std::errc() or end != digits.data() + digits.size() or
          (0xD800 <= scalar and scalar <= 0xDFFF) or 0x10FFFF < scalar)
      {
        throw read_error(make<string>("invalid hexadecimal scalar value"), make<string>(digits));
      }
      else
      {
        datum = character(scalar);
      }
    }
    else // #\<character name>
    {
      std::unordered_map<std::string, character::int_type> static const names {
        { "alarm"    , 0x07 },
        { "backspace", 0x08 },
        { "delete"   , 0x7F },
        { "escape"   , 0x1B },
        { "newline"  , 0x0A },
        { "null"     , 0x00 },
        { "return"   , 0x0D },
        { "space"    , 0x20 },
        { "tab"      , 0x09 },
      };

      auto const name = take_token_from(is);

      if (auto const iter = names.find(name); iter != names.end())
      {
        datum = character(iter->second);
      }
      else
      {
        throw read_error(make<string>("unknown character name"), make<string>("#\\" + name));
      }
    }

    return is;
  }

  auto operator <<(std::ostream & os, character const& datum) -> std::ostream &
  {
    os << cyan("#\\");

    switch (datum.codepoint)
    {
    case 0x00: return os << cyan("null"     );
    case 0x07: return os << cyan("alarm"    );
    case 0x08: return os << cyan("backspace");
    case 0x09: return os << cyan("tab"      );
    case 0x0A: return os << cyan("newline"  );
    case 0x0D: return os << cyan("return"   );
    case 0x1B: return os << cyan("escape"   );
    case 0x20: return os << cyan("space"    );
    case 0x7F: return os << cyan("delete"   );

    default:
      return os << cyan(datum.utf8());
    }
  }
} // namespace meevax::kernel
