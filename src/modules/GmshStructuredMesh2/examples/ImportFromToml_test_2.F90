!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import a structured grid from a TOML file by key
!
! ImportFromToml(tomlName, filename) opens the file, finds the table
! tomlName and imports it. The key minimal of GmshStructuredMesh2.toml
! has the required keys only:
!
!   [minimal]
!   filename = "minimal.msh"
!   pointsOnAxis1 = [[0.0, 0.0, 0.0], [1.0, 0.0, 0.0]]
!   pointsOnAxis2 = [[0.0, 0.0, 0.0], [0.0, 1.0, 0.0]]
!   transfinitePointsOnAxis1 = [4]
!   transfinitePointsOnAxis2 = [6]
!
! The missing keys take their defaults: recombineAll = true, mesh type
! Progression and coefficient 1.
!
! Needs easifemClasses built with the Gmsh SDK (USE_GMSH_SDK).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GmshStructuredMesh2_Class, ONLY: GmshStructuredMesh2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./GmshStructuredMesh2.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(GmshStructuredMesh2_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%ImportFromToml(tomlName="minimal", filename=filename)

! Test 1: required keys
BLOCK
  CALL OK(obj%filename%chars() .EQ. "minimal.msh", "filename")
  CALL OK(ALL(obj%tPoints .EQ. [2, 2]), "tPoints")
  CALL OK(ALL(obj%edge_tfp .EQ. [4, 4, 6, 6]), "edge_tfp")
  CALL OK(ABS(obj%allPoints(1, 4) - 1.0_DFP) .LT. tol .AND. &
          ABS(obj%allPoints(2, 4) - 1.0_DFP) .LT. tol, &
          "node 4 is at (1, 1)")
END BLOCK

! Test 2: defaults of the missing keys
BLOCK
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  CALL OK(obj%recombineAll, "recombineAll default is true")
  isok = .TRUE.
  DO ii = 1, obj%tEdges
    isok = isok .AND. (obj%edge_meshType(ii)%chars() .EQ. "Progression")
  END DO
  CALL OK(isok, "mesh type default is Progression")
  CALL OK(ALL(ABS(obj%edge_coeff - 1.0_DFP) .LT. tol), &
          "coefficient default is 1")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
