module shapes2d
    use types
    implicit none

    type, abstract :: shape
    contains
        procedure(area_ifc),      deferred :: area
        procedure(perimeter_ifc), deferred :: perimeter
    end type shape

    abstract interface
        function area_ifc(self) result(a)
            import :: shape, rkind
            class(shape), intent(in) :: self
            real(kind=rkind) :: a
        end function area_ifc

        function perimeter_ifc(self) result(p)
            import :: shape, rkind
            class(shape), intent(in) :: self
            real(kind=rkind) :: p
        end function perimeter_ifc
    end interface

    type, extends(shape) :: right_triangle
        real(kind=rkind) :: a, b
    contains
        procedure :: area      => right_triangle_area
        procedure :: perimeter => right_triangle_perimeter
    end type right_triangle

    type, extends(shape) :: rectangle
        real(kind=rkind) :: width, height
    contains
        procedure :: area      => rectangle_area
        procedure :: perimeter => rectangle_perimeter
    end type rectangle

    type, extends(shape) :: triangle_xy
        real(kind=rkind) :: x1, y1
        real(kind=rkind) :: x2, y2
        real(kind=rkind) :: x3, y3
    contains
        procedure :: area      => triangle_xy_area
        procedure :: perimeter => triangle_xy_perimeter
    end type triangle_xy

    type, extends(shape) :: quadrangle_xy
        real(kind=rkind) :: x1, y1
        real(kind=rkind) :: x2, y2
        real(kind=rkind) :: x3, y3
        real(kind=rkind) :: x4, y4
    contains
        procedure :: area      => quadrangle_xy_area
        procedure :: perimeter => quadrangle_xy_perimeter
    end type quadrangle_xy

contains

    ! ------------------------------------------------------------
    ! Helper: distance between two points in 2D
    pure function dist2d(x1, y1, x2, y2) result(d)
        real(kind=rkind), intent(in) :: x1, y1, x2, y2
        real(kind=rkind) :: d
        d = sqrt( (x2 - x1)**2 + (y2 - y1)**2 )
    end function dist2d

    ! Helper: area of a triangle given 3 points in 2D (shoelace / determinant)
    pure function tri_area(x1, y1, x2, y2, x3, y3) result(A)
        real(kind=rkind), intent(in) :: x1, y1, x2, y2, x3, y3
        real(kind=rkind) :: A
        A = 0.5_rkind * abs( x1*(y2 - y3) + x2*(y3 - y1) + x3*(y1 - y2) )
    end function tri_area
    ! ------------------------------------------------------------

    function right_triangle_area(self) result(A)
        class(right_triangle), intent(in) :: self
        real(kind=rkind) :: A
        A = 0.5_rkind * self%a * self%b
    end function right_triangle_area

    function right_triangle_perimeter(self) result(P)
        class(right_triangle), intent(in) :: self
        real(kind=rkind) :: P
        P = self%a + self%b + sqrt(self%a*self%a + self%b*self%b)
    end function right_triangle_perimeter

    function rectangle_area(self) result(A)
        class(rectangle), intent(in) :: self
        real(kind=rkind) :: A
        A = self%width * self%height
    end function rectangle_area

    function rectangle_perimeter(self) result(P)
        class(rectangle), intent(in) :: self
        real(kind=rkind) :: P
        P = 2.0_rkind * (self%width + self%height)
    end function rectangle_perimeter

    function triangle_xy_area(self) result(A)
        class(triangle_xy), intent(in) :: self
        real(kind=rkind) :: A
        A = tri_area(self%x1, self%y1, self%x2, self%y2, self%x3, self%y3)
    end function triangle_xy_area

    function triangle_xy_perimeter(self) result(P)
        class(triangle_xy), intent(in) :: self
        real(kind=rkind) :: P
        real(kind=rkind) :: d12, d23, d31

        d12 = dist2d(self%x1, self%y1, self%x2, self%y2)
        d23 = dist2d(self%x2, self%y2, self%x3, self%y3)
        d31 = dist2d(self%x3, self%y3, self%x1, self%y1)

        P = d12 + d23 + d31
    end function triangle_xy_perimeter

    function quadrangle_xy_area(self) result(A)
        class(quadrangle_xy), intent(in) :: self
        real(kind=rkind) :: A
        real(kind=rkind) :: A1, A2

        ! Split quadrangle into two triangles: (1,2,3) and (1,3,4)
        A1 = tri_area(self%x1, self%y1, self%x2, self%y2, self%x3, self%y3)
        A2 = tri_area(self%x1, self%y1, self%x3, self%y3, self%x4, self%y4)

        A = A1 + A2
    end function quadrangle_xy_area

    function quadrangle_xy_perimeter(self) result(P)
        class(quadrangle_xy), intent(in) :: self
        real(kind=rkind) :: P
        real(kind=rkind) :: d12, d23, d34, d41

        d12 = dist2d(self%x1, self%y1, self%x2, self%y2)
        d23 = dist2d(self%x2, self%y2, self%x3, self%y3)
        d34 = dist2d(self%x3, self%y3, self%x4, self%y4)
        d41 = dist2d(self%x4, self%y4, self%x1, self%y1)

        P = d12 + d23 + d34 + d41
    end function quadrangle_xy_perimeter

end module shapes2d
