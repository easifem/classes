!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import a structured grid from a TOML table
!
! ImportFromToml(table) reads the grid from a TOML table that the
! caller already has, then calls Initiate. Here the table comes from
! GetValue of TomlUtility; the key mesh of GmshStructuredMesh2.toml is
!
!   [mesh]
!   filename = "toml_mesh.msh"
!   recombineAll = false
!   pointsOnAxis1 = [[0.0, 0.0, 0.0], [1.0, 0.0, 0.0], [3.0, 0.0, 0.0]]
!   pointsOnAxis2 = [[0.0, 0.0, 0.0], [0.0, 2.0, 0.0], [0.0, 4.0, 0.0]]
!   transfinitePointsOnAxis1 = [3, 5]
!   transfinitePointsOnAxis2 = [2, 4]
!   meshTypeOnAxis1 = ["Bump"]
!   meshTypeOnAxis2 = ["Progression", "bump"]
!   coeffOnAxis1 = [0.5]
!   coeffOnAxis2 = [1.1, 0.2]
!
! Each row of pointsOnAxis1/2 is one point. A mesh type or a
! coefficient with one value is used on every segment of the axis.
! A mesh type that starts with P (any case) is Progression; any other
! name is Bump.
!
! Needs easifemClasses built with the Gmsh SDK (USE_GMSH_SDK).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GmshStructuredMesh2_Class, ONLY: GmshStructuredMesh2_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./GmshStructuredMesh2.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(GmshStructuredMesh2_) :: obj
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node

CALL e%SetQuietMode(math%yes)

CALL GetValue(table=table, filename=filename)
node => NULL()
CALL toml_get(table, "mesh", node)
CALL OK(ASSOCIATED(node), "table mesh found")

CALL obj%ImportFromToml(table=node)

! Test 1: filename, recombineAll and counts
BLOCK
  CALL OK(obj%filename%chars() .EQ. "toml_mesh.msh", "filename")
  CALL OK(.NOT. obj%recombineAll, "recombineAll is false")
  CALL OK(ALL(obj%tPoints .EQ. [3, 3]), "tPoints")
  CALL OK(obj%tEdges .EQ. 12, "tEdges")
  CALL OK(obj%tSurfaces .EQ. 4, "tSurfaces")
END BLOCK

! Test 2: rows of pointsOnAxis1/2 are points
BLOCK
  CALL OK(ABS(obj%allPoints(1, 5) - 1.0_DFP) .LT. tol .AND. &
          ABS(obj%allPoints(2, 5) - 2.0_DFP) .LT. tol, &
          "node 5 is at (1, 2)")
  CALL OK(ABS(obj%allPoints(1, 9) - 3.0_DFP) .LT. tol .AND. &
          ABS(obj%allPoints(2, 9) - 4.0_DFP) .LT. tol, &
          "node 9 is at (3, 4)")
END BLOCK

! Test 3: transfinite points of the edges (1-6 axis 1, 7-12 axis 2)
BLOCK
  CALL OK(ALL(obj%edge_tfp .EQ. [3, 5, 3, 5, 3, 5, 2, 2, 2, 4, 4, 4]), &
          "edge_tfp")
END BLOCK

! Test 4: one mesh type on axis 1 is used on both segments
BLOCK
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  isok = .TRUE.
  DO ii = 1, 6
    isok = isok .AND. (obj%edge_meshType(ii)%chars() .EQ. "Bump")
  END DO
  CALL OK(isok, "axis 1 edges: Bump")
END BLOCK

! Test 5: one mesh type per segment on axis 2, case does not matter
BLOCK
  CALL OK(obj%edge_meshType(7)%chars() .EQ. "Progression", &
          "edge 7: Progression")
  CALL OK(obj%edge_meshType(10)%chars() .EQ. "Bump", "edge 10: Bump")
END BLOCK

! Test 6: coefficients of the edges
BLOCK
  REAL(DFP) :: expected(12)
  expected(1:6) = 0.5_DFP
  expected(7:9) = 1.1_DFP
  expected(10:12) = 0.2_DFP
  CALL OK(ALL(ABS(obj%edge_coeff - expected) .LT. tol), "edge_coeff")
END BLOCK

CALL obj%DEALLOCATE()
node => NULL()
DEALLOCATE (table)
END PROGRAM main
