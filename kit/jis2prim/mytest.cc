#include <cppunit/TextTestRunner.h>
#include "BitmapFontTest.h"
#include "BitmapFontFileTest.h"
#include "AssumptionTest.h"
#include "PatMatchTest.h"
#include "MatchersTest.h"

int main(int ac, char **ag){
  CppUnit::TextTestRunner runner;
  runner.addTest( BitmapFontTest::suite());
  runner.addTest( BitmapFontFileTest::suite());
  runner.addTest( AssumptionTest::suite());
  runner.addTest( PatMatchTest::suite());
  runner.addTest( MatchersTest::suite());
  runner.run();
  return 0;
}
