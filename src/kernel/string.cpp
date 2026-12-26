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

#include <meevax/kernel/error.hpp>
#include <meevax/kernel/list.hpp>
#include <meevax/kernel/proper_list.hpp>
#include <meevax/kernel/string.hpp>
#include <meevax/kernel/textual_input_port.hpp>

namespace meevax::inline kernel
{
  string::string(std::string const& s)
  {
    if (auto input = std::istringstream(s))
    {
      for (auto c = take_character_from(input); not c.is_eof(); c = take_character_from(input))
      {
        characters.push_back(c);
      }
    }
  }

  auto string::utf8() const -> std::string
  {
    auto result = std::string();

    for (auto const& character : characters)
    {
      result.append(character.utf8());
    }

    return result;
  }

  auto operator ==(string const& a, string const& b) -> bool { return a.characters == b.characters; }
  auto operator !=(string const& a, string const& b) -> bool { return a.characters != b.characters; }
  auto operator < (string const& a, string const& b) -> bool { return a.characters <  b.characters; }
  auto operator <=(string const& a, string const& b) -> bool { return a.characters <= b.characters; }
  auto operator > (string const& a, string const& b) -> bool { return a.characters >  b.characters; }
  auto operator >=(string const& a, string const& b) -> bool { return a.characters >= b.characters; }

  auto operator >>(std::istream & is, string & datum) -> std::istream &
  {
    if (peek_character_from(is) != '"')
    {
      throw read_error(make<string>("not a string literal"), unit);
    }
    else
    {
      datum = take_string_from(is);
      return is;
    }
  }

  auto operator <<(std::ostream & os, string const& datum) -> std::ostream &
  {
    auto put = [&](character const& c) -> decltype(auto)
    {
      if (std::isprint(c.codepoint))
      {
        switch (c.codepoint)
        {
        case '\a': return os << red("\\a");
        case '\b': return os << red("\\b");
        case '\t': return os << red("\\t");
        case '\n': return os << red("\\n");
        case '\r': return os << red("\\r");
        case '\"': return os << red("\\\"");
        case '\\': return os << red("\\\\");
        case '|':  return os << red("\\|");

        default:
          return os << cyan(static_cast<char>(c.codepoint));
        }
      }
      else
      {
        return os << red("\\x", std::hex, std::uppercase, c.codepoint, ";");
      }
    };

    os << cyan("\"");

    for (auto const& character : datum.characters)
    {
      put(character);
    }

    return os << cyan("\"");
  }
} // namespace meevax::kernel
