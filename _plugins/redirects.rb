# Builds a small forwarding page at each address the site used to have, so old
# links and search results land on the right post instead of the 404 page.
#
# - Every post gets one at its old WordPress address, /YYYY/MM/DD/slug/.
#   WordPress dated some posts a day apart from the file name, so the days
#   either side are covered too.
# - Everything else is listed by hand in _data/redirects.yml.
module OldAddressRedirects
  class RedirectPage < Jekyll::PageWithoutAFile
    def initialize(site, from, to)
      super(site, site.source, from.gsub(%r{\A/|/\z}, ""), "index.html")
      self.content = ""
      self.data = {
        "layout" => "redirect",
        "redirect_to" => to,
        "title" => "This page has moved",
        "sitemap" => false,
      }
    end
  end

  class Generator < Jekyll::Generator
    safe true
    priority :low

    def generate(site)
      @site = site
      @taken = {}

      site.posts.docs.each do |post|
        next if post.data["published"] == false

        file_slug = post.basename_without_ext.sub(/\A\d{4}-\d{2}-\d{2}-/, "")
        slugs = [post.url.split("/").last, file_slug].uniq
        day = post.date.to_date
        [day, day - 1, day + 1].each do |d|
          slugs.each { |slug| add(d.strftime("/%Y/%m/%d/") + slug + "/", post.url) }
        end
      end

      (site.data["redirects"] || {}).each { |from, to| add(from, to) }
    end

    private

    def add(from, to)
      key = from.downcase.chomp("/")
      return if @taken[key]

      @taken[key] = true
      @site.pages << RedirectPage.new(@site, from, to)
    end
  end
end
