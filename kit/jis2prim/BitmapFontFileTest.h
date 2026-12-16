#ifndef _BITMAP_FONT_FILE_TEST_H
#define _BITMAP_FONT_FILE_TEST_H
#include <cppunit/TestCase.h>
#include <cppunit/TestCaller.h>
#include <cppunit/TestSuite.h>
#include <cppunit/TestResult.h>
#include <cppunit/TextTestRunner.h>
#include <cppunit/extensions/HelperMacros.h>
#include "BitmapFontFile.h"

class BitmapFontFileTest : public CppUnit::TestFixture {
  CPPUNIT_TEST_SUITE( BitmapFontFileTest );
  CPPUNIT_TEST( testShow );
  CPPUNIT_TEST_SUITE_END();
 private:
  BitmapFontFile *ff;
 public:
  void setUp();
  void tearDown();
  void testShow();
};
#endif /* _BITMAP_FONT_FILE_TEST_H */
