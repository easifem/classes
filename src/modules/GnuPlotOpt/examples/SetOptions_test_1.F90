!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set, append and overwrite gnuplot options
!
! The tests check that:
!
! - by default SetOptions splits the string at `;` and replaces the
!   options,
! - an empty string changes nothing,
! - `reset=.FALSE.` appends the new options,
! - `index` overwrites the given entries,
! - `index` past the end grows the vector.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: replace the options
BLOCK
  CALL obj%SetOptions(String("set grid;set key left"))
  CALL OK(SIZE(obj%options) .EQ. 2, "default: size")
  CALL OK(obj%options(1)%chars() .EQ. "set grid", "default: options(1)")
  CALL OK(obj%options(2)%chars() .EQ. "set key left", &
          "default: options(2)")
END BLOCK

! Test 2: an empty string changes nothing
BLOCK
  CALL obj%SetOptions(String(""))
  CALL OK(SIZE(obj%options) .EQ. 2, "empty: size unchanged")
END BLOCK

! Test 3: append the options
BLOCK
  CALL obj%SetOptions(String("set border 3"), reset=.FALSE.)
  CALL OK(SIZE(obj%options) .EQ. 3, "append: size")
  CALL OK(obj%options(1)%chars() .EQ. "set grid", "append: options(1)")
  CALL OK(obj%options(3)%chars() .EQ. "set border 3", &
          "append: options(3)")
END BLOCK

! Test 4: overwrite an entry
BLOCK
  CALL obj%SetOptions(String("unset grid"), index=[1])
  CALL OK(SIZE(obj%options) .EQ. 3, "overwrite: size")
  CALL OK(obj%options(1)%chars() .EQ. "unset grid", &
          "overwrite: options(1)")
  CALL OK(obj%options(2)%chars() .EQ. "set key left", &
          "overwrite: options(2) kept")
END BLOCK

! Test 5: overwrite past the end grows the vector
BLOCK
  CALL obj%SetOptions(String("set size square"), index=[4])
  CALL OK(SIZE(obj%options) .EQ. 4, "grow: size")
  CALL OK(obj%options(3)%chars() .EQ. "set border 3", &
          "grow: options(3) kept")
  CALL OK(obj%options(4)%chars() .EQ. "set size square", &
          "grow: options(4)")
END BLOCK

END PROGRAM main
