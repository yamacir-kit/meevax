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

#include <meevax/kernel/continuation.hpp>
#include <meevax/kernel/error.hpp>
#include <meevax/kernel/textual_input_port.hpp>

namespace meevax::inline kernel
{
  auto operator ==(continuation const&, continuation const&) -> bool
  {
    return true;
  }

  auto operator >>(std::istream & is, continuation &) -> std::istream &
  {
    if (take_character_from(is) != '#' or
        take_character_from(is) != 'k' or
        not is_special_character(peek_character_from(is)))
    {
      throw read_error(make<string>("not a continuation literal"), unit);
    }
    else
    {
      return is;
    }
  }

  auto operator <<(std::ostream & os, continuation const&) -> std::ostream &
  {
    return os << cyan("#k");
  }
} // namespace meevax::kernel
