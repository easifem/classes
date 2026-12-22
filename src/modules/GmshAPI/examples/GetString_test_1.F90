!> author: Shion Shimizu
! date: 2026-12-22
! summary: Read string parameters of ONELAB and string options of Gmsh
!
! GmshOnelab_%GetString returns the first value of a ONELAB string
! parameter, and an empty string if the parameter does not exist.
! GmshOption_%GetString returns the value of a string option. Both copy
! the string that Gmsh returns and free it.
!
! The tests check:
!
! - SetString then GetString of a ONELAB parameter gives the value back,
! - a second SetString replaces the value,
! - GetString of a missing ONELAB parameter gives an empty string,
! - SetString then GetString of a Gmsh option gives the value back.
!
! Needs easifemClasses built with the Gmsh SDK (USE_GMSH_SDK).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Gmsh_Class, ONLY: Gmsh_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Gmsh_) :: gmsh
INTEGER(I4B) :: ierr
CHARACTER(:), ALLOCATABLE :: avalue

CALL e%SetQuietMode(math%yes)

ierr = gmsh%Initialize()
ierr = gmsh%option%SetNumber(name="General.Terminal", VALUE=0)

! Test 1: ONELAB parameter, set and read back
BLOCK
  ierr = gmsh%onelab%SetString(name="Test/a", VALUE="abc")
  CALL OK(ierr .EQ. 0, "onelab: SetString ierr")
  ierr = gmsh%onelab%GetString(name="Test/a", VALUE=avalue)
  CALL OK(ierr .EQ. 0, "onelab: GetString ierr")
  CALL OK(avalue .EQ. "abc", "onelab: value abc")
END BLOCK

! Test 2: a second SetString replaces the value
BLOCK
  ierr = gmsh%onelab%SetString(name="Test/a", VALUE="hello world")
  ierr = gmsh%onelab%GetString(name="Test/a", VALUE=avalue)
  CALL OK(avalue .EQ. "hello world", "onelab: value replaced")
END BLOCK

! Test 3: missing ONELAB parameter
BLOCK
  ierr = gmsh%onelab%GetString(name="Test/missing", VALUE=avalue)
  CALL OK(LEN(avalue) .EQ. 0, "onelab: missing parameter is empty")
END BLOCK

! Test 4: Gmsh string option, set and read back
BLOCK
  CHARACTER(64) :: ovalue

  ierr = gmsh%option%SetString(name="General.DefaultFileName", &
                               VALUE="abc.geo")
  ierr = gmsh%option%GetString(name="General.DefaultFileName", &
                               VALUE=ovalue)
  CALL OK(ierr .EQ. 0, "option: GetString ierr")
  CALL OK(TRIM(ovalue) .EQ. "abc.geo", "option: value abc.geo")
END BLOCK

ierr = gmsh%Finalize()

END PROGRAM main
