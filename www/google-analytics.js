// Google Analytics (GA4): the lcolladotor.github.io property, so visits to
// this app count on the same visitor map as the website. gtag() is always
// defined, but the tag is not loaded when the app runs locally, so local
// testing isn't counted.
var siteMeasurementId = 'G-3CBVR6GQ07';

window.dataLayer = window.dataLayer || [];
function gtag() { dataLayer.push(arguments); }

if (!/^(localhost|127\.0\.0\.1|\[::1\])$/.test(window.location.hostname)) {
    gtag('js', new Date());
    gtag('config', siteMeasurementId);
    var gtagScript = document.createElement('script');
    gtagScript.async = true;
    gtagScript.src = 'https://www.googletagmanager.com/gtag/js?id=' +
        siteMeasurementId;
    document.head.appendChild(gtagScript);
}
