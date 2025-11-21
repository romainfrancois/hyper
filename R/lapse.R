#' Create a hyper lapse video
#'
#' @param dir input directory for image files
#' @param output output file
#' @param duration time per image in the output video
#' @param width,height width and height of the video
#' @param pattern pattern for the image files
#'
#' @export
lapse <- function(dir, output, duration = 0.1, width = 1440, height = 1920, pattern = "\\.(jpg|jpeg|png)$") {

  files <- list.files(dir, pattern = pattern, full.names = TRUE)
  if (length(files) == 0) {
    cli::cli_abort("No image files found in {.file {dir}}")
  }

  birth <- fs::file_info(files)$birth_time
  files <- files[order(birth)]

  transpose <- detect_orientation_filter(files[1])
  invisible(av::av_encode_video(
    input     = files,
    output    = output,
    framerate = 1 / duration,
    vfilter   = glue::glue("{transpose},scale={width}:{height}:force_original_aspect_ratio=decrease,pad={width}:{height}:(ow-iw)/2:(oh-ih)/2"),
    verbose   = FALSE
  ))
}

detect_orientation_filter <- function(file) {
  ori <- exifr::read_exif(file)$Orientation

  if (ori == 6) {
    return("transpose=clock")       # 90° clockwise
  } else if (ori == 8) {
    return("transpose=cclock")      # 90° counterclockwise
  } else if (ori == 3) {
    return("transpose=clock,transpose=clock")  # 180°
  } else {
    return("")  # orientation normal
  }
}
