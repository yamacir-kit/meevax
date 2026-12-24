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

#include <meevax/kernel/number.hpp>

namespace meevax::inline kernel
{
  auto complex::imag() const noexcept -> object const&
  {
    return second;
  }

  auto complex::real() const noexcept -> object const&
  {
    return first;
  }

  complex::operator std::complex<int>() const
  {
    assert(number::is_real(real()));
    assert(number::is_real(imag()));

    return std::complex(exact_integer_cast<int>(number::exact(real())),
                        exact_integer_cast<int>(number::exact(imag())));
  }

  complex::operator std::complex<double>() const
  {
    assert(number::is_real(real()));
    assert(number::is_real(imag()));

    auto to_double = [](let const& x)
    {
      if (x.is<double>())
      {
        return x.as<double>();
      }
      else
      {
        assert(x.is<float>());
        return static_cast<double>(x.as<float>());
      }
    };

    return std::complex(to_double(number::inexact(real())),
                        to_double(number::inexact(imag())));
  }

  auto operator <<(std::ostream & os, complex const& z) -> std::ostream &
  {
    if (number::equals(z.imag(), e0))
    {
      return os << z.real();
    }
    else
    {
      auto explicitly_signed = [](auto const& number)
      {
        switch (auto const s = number.external_representation(); s[0])
        {
        case '+':
        case '-':
          return s;

        default:
          return "+" + s;
        }
      };

      return os << z.real() << cyan(explicitly_signed(z.imag()), "i");
    }
  }
} // namespace meevax::kernel
