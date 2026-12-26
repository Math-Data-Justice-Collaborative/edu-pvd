function resolveImageUrl(url) {
  // GitHub's blob route serves an HTML preview instead of the underlying image.
  return url
    .replace(
      /^https:\/\/github\.com\/([\w.-]+\/[\w.-]+)\/blob\//,
      "https://raw.githubusercontent.com/$1/"
    )
    .replace(
      /^https:\/\/lh3\.googleusercontent\.com\/d\/https:\/\/drive\.google\.com\/file\/d\/([\w-]+)\/view(?:\?.*)?$/,
      "https://lh3.googleusercontent.com/d/$1"
    );
}

module.exports = resolveImageUrl;
