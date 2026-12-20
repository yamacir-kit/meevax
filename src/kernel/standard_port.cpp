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

#include <meevax/kernel/collector.hpp>
#include <meevax/kernel/standard_port.hpp>
#include <meevax/kernel/textual_input_port.hpp>
#include <meevax/kernel/textual_output_port.hpp>

namespace meevax::inline kernel
{
  struct cin : public textual_input_port
  {
    auto close() -> void override
    {}

    auto is_open() const -> bool override
    {
      return true;
    }

    auto source() const -> std::istream const& override
    {
      return std::cin;
    }

    auto source() -> std::istream & override
    {
      return std::cin;
    }
  };

  auto operator <<(std::ostream & output, cin const&) -> std::ostream &
  {
    return output << magenta("#,(") << blue("standard-input") << magenta(")");
  }

  struct cout : public textual_output_port
  {
    auto close() -> void override
    {}

    auto is_open() const -> bool override
    {
      return true;
    }

    operator std::ostream &() override
    {
      return std::cout;
    }
  };

  auto operator <<(std::ostream & output, cout const&) -> std::ostream &
  {
    return output << magenta("#,(") << blue("standard-output") << magenta(")");
  }

  struct cerr : public textual_output_port
  {
    auto close() -> void override
    {}

    auto is_open() const -> bool override
    {
      return true;
    }

    operator std::ostream &() override
    {
      return std::cerr;
    }
  };

  auto operator <<(std::ostream & output, cerr const&) -> std::ostream &
  {
    return output << magenta("#,(") << blue("standard-error") << magenta(")");
  }

  template <int N>
  auto standard_port() -> object const&
  {
    let static const port = make<std::tuple_element_t<N, std::tuple<cin, cout, cerr>>>();
    return port;
  }

  template auto standard_port<0>() -> object const&;
  template auto standard_port<1>() -> object const&;
  template auto standard_port<2>() -> object const&;
} // namespace meevax::kernel
