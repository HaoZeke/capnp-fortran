On a builder, `text_near` writes the text at the tail of the pointer segment for an empty struct pointer slot or an empty pointer-list element.
It runs when the index is in range, the handle is already read, the slot is empty and inside the segment, the text is below 536870911 bytes, and the tail has room.
The pointer is then a near pointer.
A text of 256 bytes or more uses that path when the conditions above hold.
A text of 536870911 bytes or more is passed to `capnp_new_list`.
The element count is the byte length plus 1 trailing NUL, and a count of 536870912 or more is rejected.
The longest accepted text is 536870910 bytes, Cap'n Proto C++ 1.4.0 `MAX_TEXT_SIZE`, and its element count adds 1 trailing NUL.
After `text_near` returns false, a builder whose handle is already read requests a text below 536870911 bytes from the pointer segment.
An occupied slot is left alone, so a replacement uses that request.
The object is placed in that segment only when the segment can hold it.
When the pointer segment cannot hold the object, the latest segment is tried with 1 landing-pad word in front of the object.
A new segment is opened when the latest segment cannot hold the object and that pad.
An unread handle calls the list allocator with no preferred segment.
