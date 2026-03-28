subroutine integrate_h(u_new,v_new,h,h_new,nx,ny,f,g,dt,dx,dy)

integer, intent(in) :: nx, ny 
real, intent(in) :: dt, dx, dy
real, intent(in) :: h(nx,ny), u_new(nx,ny), v_new(nx,ny)
real, intent(out):: h_new(nx,ny)

integer :: i, j
real :: dhdx, dhdy, dudx, dvdy

do j = 2, ny-1
    do i = 2, nx-1
        dudx = (u_new(i+1,j) - u_new(i-1,j)) / (2.0*dx)
        dvdy = (v_new(i,j+1) - v_new(i,j-1)) / (2.0*dy)

        dhdx = (h_new(i+1,j) - h_new(i-1,j)) / (2.0*dx)
        dhdy = (h_new(i,j+1) - h_new(i,j-1)) / (2.0*dy)

        h_new(i,j) = h(i,j) - dt * ( u_new(i,j)*dhdx + &
        h_new(i,j)*dudx + v_new(i,j)*dhdy + h_new(i,j)*dvdy )
    end do
end do

end subroutine integrate_h