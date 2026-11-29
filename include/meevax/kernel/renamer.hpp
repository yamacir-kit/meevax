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

#ifndef INCLUDED_MEEVAX_KERNEL_RENAMER_HPP
#define INCLUDED_MEEVAX_KERNEL_RENAMER_HPP

#include <meevax/kernel/object.hpp>

namespace meevax::inline kernel
{
  struct renamer
  {
    let syntactic_environment;

    let free_names;

    renamer * outer;

    let dictionary;

    explicit renamer(let const& syntactic_environment, let const& free_names = unit, renamer * outer = nullptr);

    auto rename(let const& form) -> object;

    auto rename(let const& formals, let const& bound_variables) -> object;

    auto make_syntactic_closure(let const& form, int) -> object const&;

    auto operator ()(auto&&... xs) -> decltype(auto)
    {
      return rename(std::forward<decltype(xs)>(xs)...);
    }
  };
} // namespace meevax::kernel

#endif // INCLUDED_MEEVAX_KERNEL_RENAMER_HPP
