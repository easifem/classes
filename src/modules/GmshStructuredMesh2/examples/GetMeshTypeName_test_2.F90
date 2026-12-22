!> author: Shion Shimizu
! date: 2026-12-22
! summary: An unknown mesh type code is an error in a debug build
!
! GetMeshTypeName knows the codes progression (1) and bump (2) of
! TypeGmshStructuredMesh2Opt. Any other code, here 0 and 3, raises an
! error in a debug build. The name is then "Bump", as in a release
! build.
!
! Needs easifemClasses built with the Gmsh SDK (USE_GMSH_SDK).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE GmshStructuredMesh2_Class, ONLY: GmshStructuredMesh2_
USE GmshStructuredMesh2_Class, ONLY: TypeGmshStructuredMesh2Opt
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshStructuredMesh2_) :: obj
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: a known code is not an error
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL OK(obj%GetMeshTypeName(TypeGmshStructuredMesh2Opt%progression) &
        .EQ. "Progression", "progression gives Progression")
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, "progression: no error")

! Test 2: the codes 0 and 3 give Bump
CALL OK(obj%GetMeshTypeName(0_I4B) .EQ. "Bump", "code 0 gives Bump")
CALL OK(obj%GetMeshTypeName(3_I4B) .EQ. "Bump", "code 3 gives Bump")

#ifdef DEBUG_VER
! Test 3: the codes 0 and 3 raise an error in a debug build
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 2, &
        "codes 0 and 3: debug errors")
#endif

CALL e%SetStopOnError(math%yes)

END PROGRAM main
