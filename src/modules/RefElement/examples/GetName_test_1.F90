!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetName method of the reference element classes

PROGRAM main
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Point1
USE GlobalData, ONLY: Prism6
USE GlobalData, ONLY: Pyramid5
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Tetrahedron4
USE GlobalData, ONLY: Triangle3
USE RefHexahedron_Class, ONLY: RefHexahedron_
USE RefLine_Class, ONLY: RefLine_
USE RefPoint_Class, ONLY: RefPoint_
USE RefPrism_Class, ONLY: RefPrism_
USE RefPyramid_Class, ONLY: RefPyramid_
USE RefQuadrangle_Class, ONLY: RefQuadrangle_
USE RefTetrahedron_Class, ONLY: RefTetrahedron_
USE RefTriangle_Class, ONLY: RefTriangle_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RefPoint_) :: pt
TYPE(RefLine_) :: ln
TYPE(RefTriangle_) :: tri
TYPE(RefQuadrangle_) :: quad
TYPE(RefTetrahedron_) :: tet
TYPE(RefHexahedron_) :: hex
TYPE(RefPrism_) :: prism
TYPE(RefPyramid_) :: pyr

! Test 1: GetName needs no Initiate, it returns the linear element type
CALL OK(pt%GetName() .EQ. Point1, "point: Point1")
CALL OK(ln%GetName() .EQ. Line2, "line: Line2")
CALL OK(tri%GetName() .EQ. Triangle3, "triangle: Triangle3")
CALL OK(quad%GetName() .EQ. Quadrangle4, "quadrangle: Quadrangle4")
CALL OK(tet%GetName() .EQ. Tetrahedron4, "tetrahedron: Tetrahedron4")
CALL OK(hex%GetName() .EQ. Hexahedron8, "hexahedron: Hexahedron8")
CALL OK(prism%GetName() .EQ. Prism6, "prism: Prism6")
CALL OK(pyr%GetName() .EQ. Pyramid5, "pyramid: Pyramid5")

END PROGRAM main
