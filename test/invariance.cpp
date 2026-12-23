#undef NDEBUG

#include <cassert>
#include <sstream>
#include <meevax/kernel/continuation.hpp>
#include <meevax/kernel/string.hpp>

template <typename T>
auto check(std::string const& representation) -> void
{
  auto datum = T();

  assert((std::istringstream(representation + ' ') >> datum).get() == ' ');
  assert((std::ostringstream() << datum).str() == representation);
}

auto main() -> int
{
  using namespace meevax;

  check<character>(R"(#\))");
  check<character>(R"(#\A)");
  check<character>(R"(#\x)");
  check<character>(R"(#\λ)");
  check<character>(R"(#\あ)");
  check<character>(R"(#\🧙)");
  check<character>(R"(#\alarm)");
  check<character>(R"(#\backspace)");
  check<character>(R"(#\delete)");
  check<character>(R"(#\escape)");
  check<character>(R"(#\newline)");
  check<character>(R"(#\null)");
  check<character>(R"(#\return)");
  check<character>(R"(#\space)");
  check<character>(R"(#\tab)");

  check<continuation>("#k");

  check<string>(R"("")");
  check<string>(R"("hello world")");
  check<string>(R"("\"\\\|")");
  check<string>(R"("\x0;\xA;\x7F;")");
}
