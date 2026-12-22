!> author: Shion Shimizu
! date: 2026-12-22
! summary: Mesh type names in toml must be Progression or Bump
!
! The keys meshTypeOnAxis1 and meshTypeOnAxis2 hold the names
! Progression and Bump, in any case. In GmshStructuredMesh2.toml the
! table [meshtypes] has "PROGRESSION", "bump" and "Bump": no error.
! The table [badmeshtypes] has "Bumb" and "Parabolic": each raises an
! error in a debug build and gives Bump, as in a release build.
! Edges 1 and 2 are the two segments of axis 1 at the first row.
!
! Needs easifemClasses built with the Gmsh SDK (USE_GMSH_SDK).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE GmshStructuredMesh2_Class, ONLY: GmshStructuredMesh2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./GmshStructuredMesh2.toml"
TYPE(GmshStructuredMesh2_) :: obj
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: known names in any case
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%ImportFromToml(tomlName="meshtypes", filename=filename)
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, "known: no error")
CALL OK(obj%edge_meshType(1)%chars() .EQ. "Progression", &
        "known: PROGRESSION gives Progression")
CALL OK(obj%edge_meshType(2)%chars() .EQ. "Bump", &
        "known: bump gives Bump")

! Test 2: unknown names give Bump
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%ImportFromToml(tomlName="badmeshtypes", filename=filename)
CALL OK(obj%edge_meshType(1)%chars() .EQ. "Bump", &
        "unknown: Bumb gives Bump")
CALL OK(obj%edge_meshType(2)%chars() .EQ. "Bump", &
        "unknown: Parabolic gives Bump")

#ifdef DEBUG_VER
! Test 3: each unknown name raises an error in a debug build
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 2, &
        "unknown: debug errors")
#endif

CALL e%SetStopOnError(math%yes)

END PROGRAM main
