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

#ifndef INCLUDED_MEEVAX_KERNEL_PROPER_LIST_HPP
#define INCLUDED_MEEVAX_KERNEL_PROPER_LIST_HPP

#include <meevax/kernel/iterator.hpp>
#include <ranges>

namespace meevax::inline kernel
{
  template <typename T>
  struct proper_list_view
  {
    T * p;

    explicit constexpr proper_list_view(T * p)
      : p { p }
    {}

    auto begin()
    {
      return forward_list_iterator<T, proper_list_policy>(p);
    }

    auto begin() const
    {
      return forward_list_iterator<pair const, proper_list_policy>(p);
    }

    auto end()
    {
      return std::default_sentinel_t();
    }

    auto end() const
    {
      return std::default_sentinel_t();
    }
  };

  auto is_proper_list(object const&) -> bool;

  struct proper_list_adaptor
  {
    auto operator ()(object & x) const
    {
      assert(is_proper_list(x));
      return proper_list_view(x.get());
    }

    auto operator ()(object const& x) const
    {
      assert(is_proper_list(x));
      return proper_list_view<pair const>(x.get());
    }

    auto friend operator |(object & x, proper_list_adaptor const& adaptor)
    {
      return adaptor(x);
    }

    auto friend operator |(object const& x, proper_list_adaptor const& adaptor)
    {
      return adaptor(x);
    }
  };

  auto inline constexpr as_proper_list = proper_list_adaptor();
} // namespace meevax::kernel

namespace std::ranges
{
  template <typename Pair>
  inline constexpr bool enable_borrowed_range<meevax::kernel::proper_list_view<Pair>> = true;
}

namespace meevax::inline kernel
{
  template <typename T>
  struct proper_list_of_adaptor
  {
    auto operator ()(object & xs) const requires (not std::is_const_v<T>)
    {
      return std::ranges::subrange(xs | as_proper_list) | std::views::transform([](object & x) -> decltype(auto)
      {
        return x.as<T>();
      });
    }

    auto operator ()(object const& xs) const
    {
      return std::ranges::subrange(xs | as_proper_list) | std::views::transform([](object const& x) -> decltype(auto)
      {
        return x.as<T const>();
      });
    }

    auto friend operator |(object & x, proper_list_of_adaptor const& adaptor)
    {
      return adaptor(x);
    }

    auto friend operator |(object const& x, proper_list_of_adaptor const& adaptor)
    {
      return adaptor(x);
    }
  };

  template <typename T>
  auto inline constexpr as_proper_list_of = proper_list_of_adaptor<T>();
} // namespace meevax::kernel

#endif // INCLUDED_MEEVAX_KERNEL_PROPER_LIST_HPP
