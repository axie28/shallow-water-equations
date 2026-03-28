subroutine integrate_v(u_new,v,h,v_new,nx,ny,f,g,dt,dy)

integer, intent(in) :: nx, ny 
real, intent(in) :: g, dt, dy
real, intent(in) :: f
real, intent(in) :: u_new(nx,ny), v(nx,ny), h(nx,ny)
real, intent(out) :: v_new(nx,ny)

integer :: i, j

do j = 2, ny
    do i = 2, nx-1
        v_new(i,j) = v(i,j) + f*dt*u_new(i,j) - & 
        g*dt*( h(i+1,j) - h(i-1,j) ) / (2.0*dy) ! central difference
    end do
end do

end subroutine integrate_v