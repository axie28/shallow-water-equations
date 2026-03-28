subroutine boundaries(nx,ny,g,dt,dx,dy,f,u,v,h,u_new,v_new,h_new)

! declarations

integer, intent(in) :: nx, ny 

real, intent(in) :: g, dt, dx, dy
real, intent(in) :: f
real, intent(in) :: u(nx,ny), v(nx,ny), h(nx,ny)
real, intent(out) :: u_new(nx,ny), v_new(nx,ny), h_new(nx,ny)


integer :: i, j, i_new, j_new

do j = 1, ny
  do i = 1, nx

    ! define edges
    i_right = i + 1
    i_left = i - 1
    j_top = j + 1
    j_bottom = j - 1

    ! connect bounds (needs two parts since central difference)
    if (i_right > nx) then
        i_new = 2 
    elseif (i_left < 1 ) then
        i_new = nx-1 
    elseif (j_top > ny) then
        j_new = 2
    elseif (j_bottom < 1 ) then
        j_new = ny-1
    end if

    u_new(i_new,j_new) = u(i_new,j_new) + &
    f*dt*v(i_new,j_new) - g*dt*( h(i_new+1,j_new) &
    - h(i_new-1,j_new) ) / (2.0*dx) 
    v_new(i_new,j_new) = v(i_new,j_new) + &
    f*dt*u_new(i_new,j_new) - g*dt*( h(i_new+1,j_new) &
    - h(i_new-1,j_new) ) / (2.0*dx)
    h_new(i_new,j_new) = h(i_new,j_new) - dt * &
    ( u_new(i_new,j_new)*dhdx + h_new(i_new,j_new)*dudx &
    + v_new(i_new,j_new)*dhdy + h_new(i_new,j_new)*dvdy )
    
  end do
end do

end subroutine boundaries
