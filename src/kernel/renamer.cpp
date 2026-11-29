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

#include <algorithm>
#include <meevax/kernel/boolean.hpp>
#include <meevax/kernel/identifier.hpp>
#include <meevax/kernel/identity.hpp>
#include <meevax/kernel/list.hpp>
#include <meevax/kernel/proper_list.hpp>
#include <meevax/kernel/symbol.hpp>
#include <meevax/kernel/syntactic_closure.hpp>

namespace meevax::inline kernel
{
  renamer::renamer(let const& syntactic_environment, let const& free_names, renamer * outer)
    : syntactic_environment { syntactic_environment }
    , free_names            { free_names }
    , dictionary            {}
    , outer                 { outer }
  {}

  auto renamer::rename(let const& form) -> object
  {
    assert(form.is_also<identifier>() or form.is<macro>() or form.is<null>());

    if (form.is<symbol>())
    {
      if (memq(form, free_names) != f)
      {
        return outer ? std::invoke(*outer, form) : form;
      }
      else if (let const& renaming = assq(form, dictionary); renaming != f)
      {
        return cdr(renaming);
      }
      else
      {
        return outer ? make_syntactic_closure(form, -1) : form;
      }
    }
    else
    {
      return form;
    }
  }

  auto renamer::rename(let const& formals, let const& bound_variables) -> object
  {
    auto rename_ = [&](let const& form)
    {
      assert(form.is_also<identifier>() or form.is<macro>() or form.is<null>());

      if (form.is<symbol>() and std::ranges::any_of(bound_variables | as_proper_list, [&](let const& formals)
                                                    {
                                                      return memq(form, formals) != f; // TODO variadic arguments
                                                    }))
      {
        return make_syntactic_closure(form, length(bound_variables));
      }
      else
      {
        return form;
      }
    };

    if (formals.is<pair>())
    {
      return cons(rename_(car(formals)),
                  rename(cdr(formals), bound_variables));
    }
    else
    {
      return rename_(formals);
    }
  }

  auto renamer::make_syntactic_closure(let const& form, int level) -> object const&
  {
    assert(form.is<symbol>());

    return cdar(dictionary = alist_cons(form, make<syntactic_closure>(syntactic_environment, unit, form, level), dictionary));
  }
} // namespace meevax::kernel
