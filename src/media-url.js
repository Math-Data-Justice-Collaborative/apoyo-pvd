function mediaUrl(value) {
  const url = value?.trim() || "";
  // An empty Drive path and Google Images sharing pages cannot render as photos.
  if (
    /^https?:\/\/lh3\.googleusercontent\.com\/d\/?(?:[?#].*)?$/i.test(url) ||
    /^https?:\/\/images\.app\.goo\.gl\//i.test(url)
  ) return "";
  return url;
}

module.exports = mediaUrl;
