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

#ifndef INCLUDED_MEEVAX_KERNEL_STRING_HPP
#define INCLUDED_MEEVAX_KERNEL_STRING_HPP

#include <vector>

#include <meevax/kernel/proper_list.hpp>

namespace meevax::inline kernel
{
  struct string
  {
    std::vector<character> characters;

    explicit string(std::string const&);

    template <typename... Ts>
    requires std::constructible_from<std::vector<character>, Ts...>
    explicit string(Ts&&... xs)
      : characters { std::forward<decltype(xs)>(xs)... }
    {}

    template <typename Pair>
    explicit string(proper_list_view<Pair> view)
    {
      for (let const& x : view)
      {
        characters.push_back(x.as<character>());
      }
    }

    auto utf8() const -> std::string;
  };

  auto operator ==(string const&, string const&) -> bool;
  auto operator !=(string const&, string const&) -> bool;
  auto operator < (string const&, string const&) -> bool;
  auto operator <=(string const&, string const&) -> bool;
  auto operator > (string const&, string const&) -> bool;
  auto operator >=(string const&, string const&) -> bool;

  auto operator >>(std::istream &, string &) -> std::istream &;

  auto operator <<(std::ostream &, string const&) -> std::ostream &;
} // namespace meevax::kernel

#endif // INCLUDED_MEEVAX_KERNEL_STRING_HPP
