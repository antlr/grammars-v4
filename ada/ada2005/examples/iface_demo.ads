package iface_demo is

   type Drawable is interface;

   procedure Draw (Self : Drawable) is abstract;

end iface_demo;
