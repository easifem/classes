!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Gmsh name of a transfinite mesh type code
!
! GetMeshTypeName turns the codes of TypeGmshStructuredMesh2Opt into
! the names that Gmsh expects in SetTransfiniteCurve. The object need
! not be initiated.
!
! Needs easifemClasses built with the Gmsh SDK (USE_GMSH_SDK).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GmshStructuredMesh2_Class, ONLY: GmshStructuredMesh2_
USE GmshStructuredMesh2_Class, ONLY: TypeGmshStructuredMesh2Opt
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshStructuredMesh2_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: progression
BLOCK
  CALL OK(obj%GetMeshTypeName(TypeGmshStructuredMesh2Opt%progression) &
          .EQ. "Progression", "progression gives Progression")
END BLOCK

! Test 2: bump
BLOCK
  CALL OK(obj%GetMeshTypeName(TypeGmshStructuredMesh2Opt%bump) &
          .EQ. "Bump", "bump gives Bump")
END BLOCK

END PROGRAM main
