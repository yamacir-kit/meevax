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

#ifndef INCLUDED_MEEVAX_KERNEL_ERROR_HPP
#define INCLUDED_MEEVAX_KERNEL_ERROR_HPP

#include <meevax/kernel/string.hpp>

namespace meevax::inline kernel
{
  struct error : public virtual pair // (<message> . <irritants>)
               , public std::exception
  {
    mutable std::string cache {};

    /*
       Workaround for CWG 2504: GCC 16.1.0 Can't compile if following block
       replaced with `using pair::pair;`
    */
    template <typename... Ts>
    requires std::constructible_from<pair, Ts...>
    explicit error(Ts&&... xs)
      : pair { std::forward<decltype(xs)>(xs)... }
    {}

    ~error() override = default;

    auto irritants() const noexcept -> object const&;

    virtual auto make() const -> object;

    auto message() const noexcept -> object const&;

    /*
       GCC ignores this attribute when accessed through pointer
       (https://gcc.gnu.org/bugzilla/show_bug.cgi?id=84476)
    */
    [[noreturn]]
    virtual auto raise() const -> void;

    auto report(std::ostream &) const -> std::ostream &;

    auto what() const noexcept -> char const* override;
  };

  auto operator <<(std::ostream &, error const&) -> std::ostream &;

  struct file_error : public error
  {
    using error::error;

    auto make() const -> object override;

    auto raise() const -> void override;
  };

  struct read_error : public error
  {
    read_error() = default;

    explicit read_error(object const& message, object const& irritants)
      : pair { message, irritants }
    {}

    auto make() const -> object override;

    auto raise() const -> void override;
  };
} // namespace meevax::kernel

#endif // INCLUDED_MEEVAX_KERNEL_ERROR_HPP
