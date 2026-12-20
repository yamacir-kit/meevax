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

#include <meevax/kernel/boolean.hpp>
#include <meevax/kernel/continuation.hpp>
#include <meevax/kernel/environment.hpp>
#include <meevax/kernel/eof.hpp>
#include <meevax/kernel/homogeneous_vector.hpp>
#include <meevax/kernel/interaction_environment.hpp>
#include <meevax/kernel/string.hpp>
#include <meevax/kernel/symbol.hpp>
#include <meevax/kernel/textual_input_port.hpp>
#include <meevax/kernel/vector.hpp>

namespace meevax::inline kernel
{
  textual_input_port::iterator::iterator()
    : input { nullptr }
    , value { eof_object }
  {}

  textual_input_port::iterator::iterator(textual_input_port & input)
    : input { std::addressof(input) }
    , value { input.read() }
  {}

  auto textual_input_port::iterator::operator *() -> reference
  {
    return value;
  }

  auto textual_input_port::iterator::operator ->() -> pointer
  {
    return &value;
  }

  auto textual_input_port::iterator::operator ++() -> iterator &
  {
    if (input)
    {
      value = input->read();
    }

    return *this;
  }

  auto textual_input_port::iterator::operator ++(int) -> iterator
  {
    auto copy = *this;
    operator ++();
    return copy;
  }

  auto operator ==(textual_input_port::iterator const& a,
                   textual_input_port::iterator const& b) -> bool
  {
    return eqv(a.value, b.value);
  }

  auto operator !=(textual_input_port::iterator const& a,
                   textual_input_port::iterator const& b) -> bool
  {
    return not (a == b);
  }

  textual_input_port::putback_streambuf::putback_streambuf(textual_input_port & port)
    : port { port }
  {}

  auto textual_input_port::putback_streambuf::pbackfail(int_type c) -> int_type
  {
    if (c != traits_type::eof())
    {
      chars.push_front(traits_type::to_char_type(c));
    }

    return c;
  }

  auto textual_input_port::putback_streambuf::uflow() -> int_type
  {
    if (chars.empty())
    {
      return port.source().get();
    }
    else
    {
      auto const c = traits_type::to_int_type(chars.front());
      chars.pop_front();
      return c;
    }
  }

  auto textual_input_port::putback_streambuf::underflow() -> int_type
  {
    return chars.empty() ? port.source().peek() : traits_type::to_int_type(chars.front());
  }

  struct datum_label
  {
    std::string const n;

    explicit datum_label(auto&&... xs)
      : n { std::forward<decltype(xs)>(xs)... }
    {}
  };

  auto circulate(object & xs, object const& x, std::string const& n) -> void
  {
    if (xs.is<pair>())
    {
      circulate(car(xs), x, n);

      if (cdr(xs).is<datum_label>() and cdr(xs).as<datum_label>().n == n)
      {
        cdr(xs) = x;
      }
      else
      {
        circulate(cdr(xs), x, n);
      }
    }
  }

  auto textual_input_port::at_end_of_file() const -> bool
  {
    return istream.eof();
  }

  auto textual_input_port::begin() -> iterator
  {
    return iterator(*this);
  }

  auto textual_input_port::cons(object const& a, object const& b) -> object
  {
    return meevax::cons(a, b);
  }

  auto textual_input_port::end() -> iterator
  {
    return iterator();
  }

  auto textual_input_port::get() -> object
  {
    if (auto c = take_character_from(istream); c.is_eof())
    {
      return eof_object;
    }
    else
    {
      return make<character>(c);
    }
  }

  auto textual_input_port::get(std::size_t size) -> object
  {
    if (peek_character_from(istream).is_eof())
    {
      return eof_object;
    }
    else
    {
      let s = make<string>();

      while (size-- and not peek_character_from(istream).is_eof())
      {
        s.as<string>().characters.push_back(take_character_from(istream));
      }

      return s;
    }
  }

  auto textual_input_port::get_line() -> object
  {
    if (auto line = std::string(); std::getline(istream, line))
    {
      return make<string>(line);
    }
    else
    {
      return eof_object;
    }
  }

  auto textual_input_port::get_ready() const -> bool
  {
    return static_cast<bool>(istream);
  }

  auto textual_input_port::peek() -> object
  {
    if (auto c = peek_character_from(istream); c.is_eof())
    {
      return eof_object;
    }
    else
    {
      return make<character>(c);
    }
  }

  auto concatenate(auto&&... xs)
  {
    auto ss = std::ostringstream();
    (ss << ... << xs);
    return ss.str();
  }

  template <typename T, int Base>
  auto from_chars_to(std::string_view s)
  {
    auto x = T();
    std::from_chars(s.data(), s.data() + s.size(), x, Base);
    return x;
  }

  auto textual_input_port::read() -> object
  {
    auto take_digits = [this]()
    {
      auto digits = std::string();

      for (auto c = peek_character_from(istream); '0' <= c and c <= '9'; c = peek_character_from(istream))
      {
        digits += take_character_from(istream);
      }

      return digits;
    };

    auto take_quoted = [this]
    {
      auto const quotation_mark = take_character_from(istream);

      auto s = string();

      for (auto c = take_character_from(istream); not c.is_eof(); c = take_character_from(istream))
      {
        if (c == quotation_mark)
        {
          return s;
        }
        else switch (c)
        {
        case '\\':
          switch (auto const c = take_character_from(istream); c)
          {
          case 'a': s.characters.emplace_back('\a'); break;
          case 'b': s.characters.emplace_back('\b'); break;
          case 'f': s.characters.emplace_back('\f'); break;
          case 'n': s.characters.emplace_back('\n'); break;
          case 'r': s.characters.emplace_back('\r'); break;
          case 't': s.characters.emplace_back('\t'); break;
          case 'v': s.characters.emplace_back('\v'); break;

          case 'x':
            if (auto digits = take_token_from(istream); take_character_from(istream) == ';')
            {
              s.characters.emplace_back(from_chars_to<character::int_type, 16>(digits));
              break;
            }
            else
            {
              throw read_error(make<string>("missing semicolon in hexadecimal escape"), unit);
            }

          case '\n':
          case '\r':
            for (auto c = peek_character_from(istream); character::is_ascii(c) and std::isspace(c); c = peek_character_from(istream))
            {
              take_character_from(istream);
            }
            break;

          default:
            s.characters.emplace_back(c);
            break;
          }
          break;

        default:
          s.characters.emplace_back(c);
          break;
        }
      }

      throw read_error(make<string>("an end of file is encountered after the beginning of an object's external representation, but the external representation is incomplete and therefore not parsable"), unit);
    };

    while (get_ready())
    {
      switch (peek_character_from(istream))
      {
      case EOF:
        take_character_from(istream);
        return eof_object;

      case '\t': // 0x09
      case '\n': // 0x0A
      case '\v': // 0x0B
      case '\f': // 0x0C
      case '\r': // 0x0D
      case ' ':  // 0x20
        take_character_from(istream);
        break;

      case '"':  // 0x22
        return make<string>(take_quoted());

      case '#':  // 0x23
        switch (peek_character_from(istream, 1))
        {
        case '!': // SRFI 22
          take_character_from(istream); // #

          if (auto token = take_token_from(istream); token == "!fold-case")
          {
            case_folding_for(istream) = true;
          }
          else if (token == "!no-fold-case")
          {
            case_folding_for(istream) = false;
          }
          else
          {
            while (not peek_character_from(istream).is_eof() and take_character_from(istream) != '\n')
            {}
          }

          return read();

        case ',': // SRFI 10
          take_character_from(istream); // #
          take_character_from(istream); // ,
          return interaction_environment().as<environment>().evaluate(read());

        case ';': // SRFI 62
          take_character_from(istream); // #
          take_character_from(istream); // ;
          read(); // Discard an expression.
          return read();

        case '"':
          take_character_from(istream); // #
          return make_symbol(take_quoted().utf8());

        case '0':
        case '1':
        case '2':
        case '3':
        case '4':
        case '5':
        case '6':
        case '7':
        case '8':
        case '9':
          {
            take_character_from(istream); // #

            auto n = take_digits();

            switch (auto c = take_character_from(istream))
            {
            case '#':
              if (auto iter = datum_labels.find(n); iter != datum_labels.end())
              {
                return iter->second;
              }
              else
              {
                throw read_error(make<string>("it is an error to attempt a forward reference"),
                                 make<string>('#' + n + '#'));
              }

            case '=':
              if (auto [iter, success] = datum_labels.emplace(n, make<datum_label>(n)); success)
              {
                if (let xs = read(); xs != iter->second)
                {
                  circulate(xs, xs, n);
                  datum_labels.erase(n);
                  return xs;
                }
                else
                {
                  return nullptr;
                }
              }
              else
              {
                throw read_error(make<string>("duplicated datum-label declaration"),
                                 make<string>(n));
              }

            default:
              throw read_error(make<string>("unknown discriminator"),
                               make<string>(concatenate('#', n, c)));
            }
          }

        case 'b':
          take_character_from(istream); // #
          take_character_from(istream); // b

          switch (peek_character_from(istream))
          {
          case '#':
            take_character_from(istream);
            return make_number(read().external_representation(), 2);

          default:
            return make_number(take_token_from(istream), 2);
          }

        case 'd':
          take_character_from(istream); // #
          take_character_from(istream); // d

          switch (peek_character_from(istream))
          {
          case '#':
            take_character_from(istream);
            return make_number(read().external_representation(), 10);

          default:
            return make_number(take_token_from(istream), 10);
          }

        case 'e':
          take_character_from(istream); // #
          take_character_from(istream); // e
          return number::exact(read()); // NOTE: Same as #,(exact (read))

        case 'f':
          take_character_from(istream); // #

          if (auto const token = take_token_from(istream); token == "f" or token == "false")
          {
            return f;
          }
          else if (token == "f32" and peek_character_from(istream) == '(')
          {
            return make<f32vector>(read() | as_proper_list);
          }
          else if (token == "f64" and peek_character_from(istream) == '(')
          {
            return make<f64vector>(read() | as_proper_list);
          }
          else
          {
            throw read_error(make<string>("An unknown literal expression was encountered"),
                             make<string>("#" + token));
          }

        case 'i':
          take_character_from(istream); // #
          take_character_from(istream); // i
          return number::inexact(read()); // NOTE: Same as #,(inexact (read))

        case 'k':
          take_character_from(istream); // #
          take_token_from(istream);
          return make<continuation>();

        case 'o':
          take_character_from(istream); // #
          take_character_from(istream); // o

          switch (peek_character_from(istream))
          {
          case '#':
            take_character_from(istream);
            return make_number(read().external_representation(), 8);

          default:
            return make_number(take_token_from(istream), 8);
          }

        case 's':
          take_character_from(istream); // #
          take_character_from(istream); // s

          switch (auto const n = take_digits(); std::stoi(n))
          {
          case 8:
            return make<s8vector>(read() | as_proper_list);

          case 16:
            return make<s16vector>(read() | as_proper_list);

          case 32:
            return make<s32vector>(read() | as_proper_list);

          case 64:
            return make<s64vector>(read() | as_proper_list);

          default:
            throw read_error(make<string>("An unknown literal expression was encountered"),
                             make<string>("#s" + n));
          }

        case 't':
          take_character_from(istream); // #
          take_token_from(istream); // t
          return t;

        case 'u':
          take_character_from(istream); // #
          take_character_from(istream); // u

          switch (auto const n = take_digits(); std::stoi(n))
          {
          case 8:
            return make<u8vector>(read() | as_proper_list);

          case 16:
            return make<u16vector>(read() | as_proper_list);

          case 32:
            return make<u32vector>(read() | as_proper_list);

          case 64:
            return make<u64vector>(read() | as_proper_list);

          default:
            throw read_error(make<string>("An unknown literal expression was encountered"),
                             make<string>("#u" + n));
          }

        case 'x':
          take_character_from(istream); // #
          take_character_from(istream); // x

          switch (peek_character_from(istream))
          {
          case '#':
            take_character_from(istream);
            return make_number(read().external_representation(), 16);

          default:
            return make_number(take_token_from(istream), 16);
          }

        case '(':
          take_character_from(istream); // #
          return make<vector>(read() | as_proper_list);

        case '\\':
          take_character_from(istream); // #
          take_character_from(istream);

          if (is_special_character(peek_character_from(istream, 1))) // #\<character>
          {
            return make<character>(take_character_from(istream));
          }
          else if (peek_character_from(istream) == 'x') // #\x<hex scalar value>
          {
            take_character_from(istream); // x
            return make<character>(from_chars_to<character::int_type, 16>(take_token_from(istream)));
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

            auto name = take_token_from(istream);

            if (auto iter = names.find(name); iter != names.end())
            {
              return make<character>(iter->second);
            }
            else
            {
              throw read_error(make<string>("unknown character name"),
                               make<string>("\\#" + name));
            }
          }

        case '|': // SRFI 30
          take_character_from(istream); // #
          take_character_from(istream); // |

          for (auto nest = 1; nest; )
          {
            switch (take_character_from(istream))
            {
            case EOF:
              throw read_error(make<string>("an end of file is encountered after the beginning of an object's external representation, but the external representation is incomplete and therefore not parsable"), unit);

            case '#':
              switch (peek_character_from(istream))
              {
              case '|':
                take_character_from(istream);
                ++nest;
                [[fallthrough]];

              default:
                continue;
              }

            case '|':
              switch (peek_character_from(istream))
              {
              case '#':
                take_character_from(istream);
                --nest;
                [[fallthrough]];

              default:
                continue;
              }

            default:
              continue;
            }
          }

          return read();

        default:
          take_character_from(istream); // #
          throw read_error(make<string>("unknown discriminator"), make<character>(take_character_from(istream)));
        }

      case '\'': // 0x27
        take_character_from(istream);
        return list(make_symbol("quote"), read());

      case '(':  // 0x28
        {
          take_character_from(istream);

          auto read_list = [this](auto const& read_list) -> object
          {
            try
            {
              let const& x = read();

              return cons(x, read_list(read_list));
            }
            catch (std::integral_constant<char, ')'> const&)
            {
              return nullptr;
            }
            catch (std::integral_constant<char, '.'> const&)
            {
              let const x = read();
              while (get_ready() and take_character_from(istream) != ')')
              {}
              return x;
            }
          };

          return read_list(read_list);
        }

      case ')':  // 0x29
        take_character_from(istream);
        throw std::integral_constant<char, ')'>();

      case ',':  // 0x2C
        take_character_from(istream);

        switch (peek_character_from(istream))
        {
        case '@':
          take_character_from(istream);
          return list(make_symbol("unquote-splicing"), read());

        default:
          return list(make_symbol("unquote"), read());
        }

      case ';':  // 0x3B
        while (not peek_character_from(istream).is_eof() and take_character_from(istream) != '\n')
        {}

        break;

      case '`':  // 0x60
        take_character_from(istream);
        return list(make_symbol("quasiquote"), read());

      case '|':  // 0x7C
        return make_symbol(take_quoted().utf8());

      case '[':  // 0x5B
      case ']':  // 0x5D
      case '{':  // 0x7B
      case '}':  // 0x7D
        throw read_error(make<string>("left and right square and curly brackets (braces) are reserved for possible future extensions to the language"),
                         make<character>(take_character_from(istream)));

      default:
        if (auto && token = take_token_from(istream); token == ".")
        {
          throw std::integral_constant<char, '.'>();
        }
        else try
        {
          return make_number(token, 10);
        }
        catch (std::invalid_argument const&)
        {
          return make_symbol(token);
        }
      }
    }

    throw read_error(make<string>("underlying input stream went into a not good state"), unit);
  }

  auto peek_character_from(std::istream & istream, std::size_t character_offset) -> character
  {
    auto chars = std::string();

    auto result = character();

    auto const rdstate = istream.rdstate();

    do
    {
      if (result = take_character_from(istream); result.is_eof())
      {
        istream.clear(rdstate | (istream.rdstate() & std::ios::badbit));
      }
      else
      {
        chars += result.utf8();
      }
    }
    while (not result.is_eof() and character_offset--);

    for (auto c : chars | std::views::reverse)
    {
      if (not istream.putback(c))
      {
        throw read_error(make<string>("failed to putback UTF-8 character"), unit);
      }
    }

    return result;
  }

  auto take_character_from(std::istream & istream) -> character
  {
    /*
       Unicode Standard, Table 3-7. Well-Formed UTF-8 Byte Sequences.
    */
    if (auto const c_1 = istream.get(); not (character::is_eof(c_1) or character::is_ascii(c_1) or (0xC2 <= c_1 and c_1 <= 0xF4)))
    {
      throw read_error(make<string>("ill-formed UTF-8 byte sequence"), unit);
    }
    else if (character::is_eof(c_1) or character::is_ascii(c_1))
    {
      return character(c_1);
    }
    else if (auto const c_2 = istream.get();
             not ((0xC2 <= c_1 and c_1 <= 0xDF and 0x80 <= c_2 and c_2 <= 0xBF) or
                  (                c_1 == 0xE0 and 0xA0 <= c_2 and c_2 <= 0xBF) or
                  (0xE1 <= c_1 and c_1 <= 0xEC and 0x80 <= c_2 and c_2 <= 0xBF) or
                  (                c_1 == 0xED and 0x80 <= c_2 and c_2 <= 0x9F) or
                  (0xEE <= c_1 and c_1 <= 0xEF and 0x80 <= c_2 and c_2 <= 0xBF) or
                  (                c_1 == 0xF0 and 0x90 <= c_2 and c_2 <= 0xBF) or
                  (0xF1 <= c_1 and c_1 <= 0xF3 and 0x80 <= c_2 and c_2 <= 0xBF) or
                  (                c_1 == 0xF4 and 0x80 <= c_2 and c_2 <= 0x8F)))
    {
      throw read_error(make<string>("ill-formed UTF-8 byte sequence"), unit);
    }
    else if (c_1 <= 0xDF)
    {
      return character((c_1 & 0x1F) << 6 |
                       (c_2 & 0x3F));
    }
    else if (auto const c_3 = istream.get(); not (0x80 <= c_3 and c_3 <= 0xBF))
    {
      throw read_error(make<string>("ill-formed UTF-8 byte sequence"), unit);
    }
    else if (c_1 <= 0xEF)
    {
      return character((c_1 & 0x0F) << 12 |
                       (c_2 & 0x3F) <<  6 |
                       (c_3 & 0x3F));
    }
    else if (auto const c_4 = istream.get(); not (0x80 <= c_4 and c_4 <= 0xBF))
    {
      throw read_error(make<string>("ill-formed UTF-8 byte sequence"), unit);
    }
    else
    {
      return character((c_1 & 0x07) << 18 |
                       (c_2 & 0x3F) << 12 |
                       (c_3 & 0x3F) <<  6 |
                       (c_4 & 0x3F));
    }
  }

  auto take_token_from(std::istream & istream) -> std::string
  {
    auto token = string();

    for (auto const fold_case = case_folding_for(istream); not is_special_character(peek_character_from(istream)); )
    {
      token.characters.emplace_back(fold_case ? take_character_from(istream).downcase()
                                              : take_character_from(istream));
    }

    return token.utf8();
  }

  auto case_folding_for(std::istream & is) -> long &
  {
    auto static const index = std::ios_base::xalloc();

    return is.iword(index);
  }
} // namespace meevax::kernel
