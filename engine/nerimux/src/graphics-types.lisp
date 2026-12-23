(in-package #:nerimux/terminal/types)

(deftype rgba-pixels ()
  "Four octets a pixel, red, green, blue and alpha, rows from the top.  Alpha is
   not premultiplied."
  '(simple-array (unsigned-byte 8) (*)))

(defstruct graphics-image
  "A picture a program transmitted.  PIXELS holds WIDTH by HEIGHT pixels and is
   never modified once stored.  NUMBER is the image number the program chose, or 0."
  (id 0 :type (unsigned-byte 32))
  (number 0 :type (unsigned-byte 32))
  (width 0 :type (integer 0))
  (height 0 :type (integer 0))
  (pixels nil :type (or null rgba-pixels)))

(defstruct graphics-placement
  "One showing of IMAGE.  PIXELS, WIDTH and HEIGHT are what is drawn: the image's
   own pixels, or a cropped or scaled copy of them.  Removing the placement sets
   PIXELS to NIL, and the cells that still hold a slice of it then show nothing.
   ID is the placement id the program chose, or 0, and Z its z-index."
  (image nil :type (or null graphics-image))
  (id 0 :type (unsigned-byte 32))
  (width 0 :type (integer 0))
  (height 0 :type (integer 0))
  (pixels nil :type (or null rgba-pixels))
  (below-text-p nil :type boolean)
  (z 0 :type (signed-byte 32)))

(defstruct image-slice
  "What one cell shows of PLACEMENT: the placement's pixel at X, Y lies at the top
   left corner of the cell.  Either may be negative or beyond the placement, where
   there is nothing to show."
  (placement nil :type graphics-placement)
  (x 0 :type integer)
  (y 0 :type integer))

(defconstant +first-allocated-image-id+ #x40000000
  "Where the ids chosen for images sent with only a number start, away from the
   small ids programs choose themselves.")

(defconstant +graphics-prune-threshold+ 256
  "How many placements are kept before looking for ones no cell shows any more.")

(defstruct graphics-upload
  "An image being received, perhaps over several commands.  KEYS are the control
   keys of the first.  CHUNKS holds the decoded payloads, latest first, and SIZE
   their total length.  FAILURE is why it cannot succeed, to be reported at its end."
  (keys nil :type list)
  (chunks nil :type list)
  (size 0 :type (integer 0))
  (failure nil :type (or null condition)))

(defstruct graphics-store
  "The pictures of one screen.  IMAGES and PLACEMENTS are latest first.  A
   placement whose cells have all been overwritten stays listed until a prune."
  (images nil :type list)
  (placements nil :type list)
  (upload nil :type (or null graphics-upload))
  (next-id +first-allocated-image-id+ :type (unsigned-byte 32))
  (prune-at +graphics-prune-threshold+ :type (integer 0)))
