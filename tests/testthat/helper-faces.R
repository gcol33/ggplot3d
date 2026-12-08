# Packet whose faces take the fill colours `fill`, recycled over the faces,
# and, where given, the alpha_mode = "surface" sheets `sheet`.
face_fill_packet <- function(packet, fill, sheet = NULL) {
  columns <- ggplot3d:::face_fill_table_3d(rep_len(fill, length(packet$faces$offset)))
  if (!is.null(sheet)) columns$sheet <- rep_len(as.integer(sheet), length(packet$faces$offset))
  packet$faces <- ggplot3d:::set_face_columns_3d(packet$faces, columns)
  packet
}
